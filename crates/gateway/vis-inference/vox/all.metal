#include <metal_stdlib>
using namespace metal;
kernel void rms(device float*x [[buffer(0)]],device float*y [[buffer(1)]],device const bfloat*w [[buffer(2)]],constant uint&d [[buffer(3)]],uint i [[threadgroup_position_in_grid]],uint t [[thread_index_in_threadgroup]]){
 threadgroup float partial[4];
 float s=0;
 for(uint j=t;j<d;j+=128){float v=x[i*d+j];s+=v*v;}
 s=simd_sum(s);
 if(t%32==0)partial[t/32]=s;
 threadgroup_barrier(mem_flags::mem_threadgroup);
 float r=rsqrt((partial[0]+partial[1]+partial[2]+partial[3])/d+1e-5f);
 for(uint j=t;j<d;j+=128)y[i*d+j]=x[i*d+j]*r*float(w[j]);
}
kernel void plus_res(device float*x [[buffer(0)]],device float*y [[buffer(1)]],uint i [[thread_position_in_grid]]){x[i]+=y[i];}
kernel void gated(device float*x [[buffer(0)]],device float*y [[buffer(1)]],uint i [[thread_position_in_grid]]){float v=x[i];x[i]=v/(1+exp(-v))*y[i];}
#include <metal_stdlib>
using namespace metal;

#define UNROLL _Pragma("clang loop unroll(full)")

typedef simdgroup_matrix<float, 8, 8> mat8;

static inline float4 nib(uint w, uint base) {
    return float4((uint4(w) >> (uint4(0, 4, 8, 12) + base)) & 15u);
}

// B: number of 8-row blocks, TAIL: last block has fewer than 8 valid rows.
// Each simdgroup covers the full output tile over an interleaved quarter of K.
template <ushort B, bool TAIL>
static inline void accumulate(device const float* x,
                              device const uint* wr,
                              device const bfloat* sr,
                              device const bfloat* br,
                              threadgroup float4* W,
                              threadgroup float4* X,
                              uint K, uint rows, uint sg, uint lane) {
    const uint G = K / 64;
    threadgroup float* Wf = (threadgroup float*)W;
    threadgroup const float* Xf = (threadgroup const float*)X;

    mat8 acc[4][B];
    UNROLL for (ushort j = 0; j < 4; j++)
        UNROLL for (ushort r = 0; r < B; r++)
            acc[j][r] = make_filled_simdgroup_matrix<float, 8, 8>(0.0f);

    const uint tailRow = (B - 1) * 8 + (lane >> 2);
    const uint tailCol = (lane & 3) * 8;
    const bool tailValid = tailRow < rows;

    for (uint g = sg; g < G; g += 4) {
        const float sc = float(sr[g]);
        const float bi = float(br[g]);

        UNROLL for (ushort h = 0; h < 2; h++) {
            const uint k0 = g * 64 + h * 32;
            const uint4 q = uint4(*(device const packed_uint4*)(wr + g * 8 + h * 4));

            simdgroup_barrier(mem_flags::mem_threadgroup);

            // Lane l expands 32 weights of output column l.
            UNROLL for (ushort i = 0; i < 4; i++) {
                W[lane * 8 + i * 2]     = fma(nib(q[i], 0),  float4(sc), float4(bi));
                W[lane * 8 + i * 2 + 1] = fma(nib(q[i], 16), float4(sc), float4(bi));
            }

            if (TAIL) {
                float4 u = 0.0f, v = 0.0f;
                if (tailValid) {
                    device const float* p = x + tailRow * K + k0 + tailCol;
                    u = float4(*(device const packed_float4*)p);
                    v = float4(*(device const packed_float4*)(p + 4));
                }
                X[lane * 2]     = u;
                X[lane * 2 + 1] = v;
            }

            simdgroup_barrier(mem_flags::mem_threadgroup);

            UNROLL for (ushort c = 0; c < 4; c++) {
                mat8 xt[B];
                UNROLL for (ushort r = 0; r < B; r++) {
                    if (TAIL && r == B - 1)
                        simdgroup_load(xt[r], Xf + c * 8, 32, ulong2(0), true);
                    else
                        simdgroup_load(xt[r], x + r * 8 * K + k0 + c * 8, K, ulong2(0), true);
                }
                UNROLL for (ushort j = 0; j < 4; j++) {
                    mat8 wm;
                    simdgroup_load(wm, Wf + j * 256 + c * 8, 32);
                    // Transposed product: Y^T += W * X^T
                    UNROLL for (ushort r = 0; r < B; r++)
                        simdgroup_multiply_accumulate(acc[j][r], wm, xt[r], acc[j][r]);
                }
            }
        }
    }

    // The weight scratch is reused for the partial sums, up to 32x32.
    simdgroup_barrier(mem_flags::mem_threadgroup);
    UNROLL for (ushort j = 0; j < 4; j++)
        UNROLL for (ushort r = 0; r < B; r++)
            simdgroup_store(acc[j][r], Wf + r * 256 + j * 8, 32, ulong2(0), true);
}

// Single-row path: direct dot products, no weight scratch required.
static inline float dotRow(device const float* x,
                           device const uint* wr,
                           device const bfloat* sr,
                           device const bfloat* br,
                           uint G, uint sg) {
    float acc = 0.0f;
    for (uint g = sg; g < G; g += 4) {
        float4 d = 0.0f, t = 0.0f;
        UNROLL for (ushort h = 0; h < 2; h++) {
            const uint4 q = uint4(*(device const packed_uint4*)(wr + g * 8 + h * 4));
            device const packed_float4* p =
                (device const packed_float4*)(x + g * 64 + h * 32);
            UNROLL for (ushort i = 0; i < 4; i++) {
                const float4 u = float4(p[i * 2]);
                const float4 v = float4(p[i * 2 + 1]);
                d = fma(nib(q[i], 0), u, d);
                d = fma(nib(q[i], 16), v, d);
                t += u + v;
            }
        }
        const float4 one = 1.0f;
        acc += float(sr[g]) * dot(d, one) + float(br[g]) * dot(t, one);
    }
    return acc;
}

[[max_total_threads_per_threadgroup(128)]]
kernel void linear(
    device const float*  x   [[buffer(0)]],
    device float*        q   [[buffer(1)]],
    device float*        k   [[buffer(2)]],
    device float*        v   [[buffer(3)]],
    device const uint*   qw  [[buffer(4)]],
    device const bfloat* qs  [[buffer(5)]],
    device const bfloat* qb  [[buffer(6)]],
    device const uint*   kw  [[buffer(7)]],
    device const bfloat* ks  [[buffer(8)]],
    device const bfloat* kb  [[buffer(9)]],
    device const uint*   vw  [[buffer(10)]],
    device const bfloat* vs  [[buffer(11)]],
    device const bfloat* vb  [[buffer(12)]],
    constant uint4 &dims [[buffer(13)]],
                   constant uint2 &batch [[buffer(14)]],
                   uint gid [[threadgroup_position_in_grid]],
                   uint sg [[simdgroup_index_in_threadgroup]],
                   uint lane [[thread_index_in_simdgroup]]) {
    threadgroup float4 W[1024]; // 4 simdgroups x 32 outputs x 32 inputs
    threadgroup float4 X[256];  // 4 simdgroups x 8 rows x 32 inputs

    uint M=batch.x, K=dims.x, N=dims.y;
    uint tile=gid%((N+dims.z+dims.w)/32);
    uint mt=gid/((N+dims.z+dims.w)/32);
    device float*y=q;
    device const uint*w=qw;
    device const bfloat*s=qs;
    device const bfloat*b=qb;
    if(tile>=(dims.y+dims.z)/32){
      tile-=(dims.y+dims.z)/32; N=dims.w; y=v; w=vw; s=vs; b=vb;
    }else if(tile>=dims.y/32){
      tile-=dims.y/32; N=dims.z; y=k; w=kw; s=ks; b=kb;
    }
    const uint G=K/64,m0=mt*batch.y,n0=tile*32;
    if (m0 >= M) return;
    const uint rows = min(batch.y, M - m0);

    const uint n = n0 + lane;
    device const float* xt = x + m0 * K;
    device float* yt = y + m0 * N + n0;
    device const uint* wr = w + n * (K / 8);
    device const bfloat* sr = s + n * G;
    device const bfloat* br = b + n * G;

    if (rows == 1 && batch.y == 24) {
        threadgroup float* P = (threadgroup float*)W;
        P[sg * 32 + lane] = dotRow(xt, wr, sr, br, G, sg);
        threadgroup_barrier(mem_flags::mem_threadgroup);
        if (sg == 0)
            yt[lane] = (P[lane] + P[32 + lane]) + (P[64 + lane] + P[96 + lane]);
        return;
    }

    threadgroup float4* Ws = W + sg * 256;
    threadgroup float4* Xs = X + sg * 64;

    if (rows == 32)
        accumulate<4, false>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);
    else if (rows > 24)
        accumulate<4, true>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);
    else if (rows > 16)
        accumulate<3, true>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);
    else if (rows == 16)
        accumulate<2, false>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);
    else if (rows > 8)
        accumulate<2, true>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);
    else if (rows == 8)
        accumulate<1, false>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);
    else
        accumulate<1, true>(xt, wr, sr, br, Ws, Xs, K, rows, sg, lane);

    threadgroup_barrier(mem_flags::mem_threadgroup);

    // 128 threads x 4 floats cover the 32x32 tile; rows past M are masked.
    for(uint t=sg*32+lane;t<256;t+=128){
    const uint row = t >> 3;
    if (row < rows) {
        const float4 v = (W[t] + W[256 + t]) + (W[512 + t] + W[768 + t]);
        *(device packed_float4*)(yt + row * N + (t & 7) * 4) = packed_float4(v);
    }
}
}
kernel void rope(device float *q [[buffer(0)]],
                 device float *k [[buffer(1)]],
                 device float *v [[buffer(2)]],
                 device const float *cs [[buffer(3)]],
                 device const float *sn [[buffer(4)]],
                 constant uint4 &dim [[buffer(5)]],
                 uint id [[thread_position_in_grid]])
{
    // v is bound for layout only: its new rows need no rotation.
    if (dim.w == 0) return;
    uint j = id & 63;
    uint r = id >> 6;
    uint i = r / 18;
    uint h = r - i * 18;
    if (i >= dim.x) return;

    uint b = (i % dim.y) * 64 + j;
    float c = cs[b], s = sn[b];

    // heads 0..15 rotate q, 16..17 rotate the newly appended k rows
    device float *p = h < 16 ? q + (i * 16 + h) * 128 + j
                             : k + (dim.z + i) * 256 + (h - 16) * 128 + j;
    float x = p[0], y = p[64];
    p[0]  = x * c - y * s;
    p[64] = x * s + y * c;
}

// 128 threads = 4 simdgroups x 32 lanes. Each simdgroup handles every 4th
// position, each lane owns 4 of the 128 channels. The softmax keeps a running
// max and rescales, so a single pass over k and v and one barrier suffice.
kernel void attend(device const float *q [[buffer(0)]],
                   device const float *k [[buffer(1)]],
                   device const float *v [[buffer(2)]],
                   device float *out [[buffer(3)]],
                   constant uint4 &dim [[buffer(4)]],
                   uint gid [[threadgroup_position_in_grid]],
                   uint sg [[simdgroup_index_in_threadgroup]],
                   uint lane [[thread_index_in_simdgroup]])
{
    threadgroup float4 to[128];
    threadgroup float tm[4];
    threadgroup float ts[4];

    uint i = gid >> 4;
    uint j = gid & 15;
    bool causal = dim.w != 0;
    uint start = causal ? 0 : i / dim.y * dim.y;
    uint stop = causal ? i + dim.z + 1 : dim.y;

    float4 qv = ((device const float4 *)(q + gid * 128))[lane] * 0.08838834765f;

    uint base = (start + sg) * 256 + (j >> 3) * 128;
    device const float4 *kp = (device const float4 *)(k + base) + lane;
    device const float4 *vp = (device const float4 *)(v + base) + lane;

    float m = -1e20f; // finite sentinel, safe under fast math
    float sum = 0;
    float4 o = 0;

    for (uint t = sg; t < stop; t += 4) {
        float z = simd_sum(dot(qv, *kp));
        float d = z - m;
        bool up = d > 0;
        float e = exp(-abs(d));
        float a = up ? e : 1.0f; // rescale of the running accumulation
        float w = up ? 1.0f : e; // weight of this position
        m = up ? z : m;
        sum = sum * a + w;
        o = o * a + *vp * w;
        kp += 256; // 4 rows of 64 float4
        vp += 256;
    }

    to[sg * 32 + lane] = o;
    if (lane == 0) {
        tm[sg] = m;
        ts[sg] = sum;
    }
    threadgroup_barrier(mem_flags::mem_threadgroup);
    if (sg != 0) return;

    float4 ms = float4(tm[0], tm[1], tm[2], tm[3]);
    float4 ss = float4(ts[0], ts[1], ts[2], ts[3]);
    float mx = max(max(ms.x, ms.y), max(ms.z, ms.w));
    float4 f = exp(ms - mx);
    f /= dot(f, ss);

    ((device float4 *)(out + gid * 128))[lane] =
        to[lane] * f.x + to[32 + lane] * f.y +
        to[64 + lane] * f.z + to[96 + lane] * f.w;
}
// Dispatch: dispatchThreads((Nq + Nk + Nv) * 8), threadsPerThreadgroup 128 (1D).
// Each 32-wide SIMD group produces 4 consecutive rows of the virtual [q; k; v] output.

static inline float qdot16(uint2 w, float4 e0, float4 o0, float4 e1, float4 o1) {
    const uint2 lo = w & 0x0f0f0f0fu;
    const uint2 hi = (w >> 4) & 0x0f0f0f0fu;
    float4 t = e0 * float4(as_type<uchar4>(lo.x));
    t = fma(o0, float4(as_type<uchar4>(hi.x)), t);
    t = fma(e1, float4(as_type<uchar4>(lo.y)), t);
    t = fma(o1, float4(as_type<uchar4>(hi.y)), t);
    return t.x + t.y + t.z + t.w;
}

[[max_total_threads_per_threadgroup(128)]]
kernel void mv(
    device const float*  x   [[buffer(0)]],
    device float*        q   [[buffer(1)]],
    device float*        k   [[buffer(2)]],
    device float*        v   [[buffer(3)]],
    device const uint*   qw  [[buffer(4)]],
    device const bfloat* qs  [[buffer(5)]],
    device const bfloat* qb  [[buffer(6)]],
    device const uint*   kw  [[buffer(7)]],
    device const bfloat* ks  [[buffer(8)]],
    device const bfloat* kb  [[buffer(9)]],
    device const uint*   vw  [[buffer(10)]],
    device const bfloat* vs  [[buffer(11)]],
    device const bfloat* vb  [[buffer(12)]],
    constant uint4&      dim [[buffer(13)]],
    uint gid [[thread_position_in_grid]])
{
    const uint K  = dim.x;
    const uint Nq = dim.y;
    const uint Nk = dim.z;
    const uint Nv = dim.w;

    const uint lane = gid & 31u;
    uint row = (gid >> 5) << 2;
    if (row >= Nq + Nk + Nv) return;

    // Row counts are multiples of 64, so a 4-row block never straddles matrices.
    device const uint*   w = qw;
    device const bfloat* s = qs;
    device const bfloat* b = qb;
    device float*        y = q;
    if (row >= Nq + Nk) {
        row -= Nq + Nk;
        w = vw; s = vs; b = vb; y = v;
    } else if (row >= Nq) {
        row -= Nq;
        w = kw; s = ks; b = kb; y = k;
    }

    const uint W = K >> 3;   // uints per row
    const uint G = K >> 6;   // quantization groups per row

    device const uint* w0 = w + row * W;
    device const uint* w1 = w0 + W;
    device const uint* w2 = w1 + W;
    device const uint* w3 = w2 + W;

    device const bfloat* s0 = s + row * G;
    device const bfloat* s1 = s0 + G;
    device const bfloat* s2 = s1 + G;
    device const bfloat* s3 = s2 + G;

    device const bfloat* b0 = b + row * G;
    device const bfloat* b1 = b0 + G;
    device const bfloat* b2 = b1 + G;
    device const bfloat* b3 = b2 + G;

    float4 acc = float4(0.0f);

    // Each lane consumes 16 columns; a SIMD group sweeps 512 contiguous columns
    // per iteration. Any K that is a multiple of 64 is handled by the bound.
    for (uint c = lane << 4; c < K; c += 512u) {
        device const packed_float4* xp = (device const packed_float4*)(x + c);
        const float4 x0 = float4(xp[0]);
        const float4 x1 = float4(xp[1]);
        const float4 x2 = float4(xp[2]);
        const float4 x3 = float4(xp[3]);

        // Low nibbles hold even columns, high nibbles hold odd columns.
        const float4 e0 = float4(x0.xz, x1.xz);
        const float4 o0 = float4(x0.yw, x1.yw);
        const float4 e1 = float4(x2.xz, x3.xz);
        const float4 o1 = float4(x2.yw, x3.yw);

        const float4 xs4 = (x0 + x1) + (x2 + x3);
        const float  xs  = (xs4.x + xs4.y) + (xs4.z + xs4.w);

        const uint i = c >> 3;
        const uint g = c >> 6;

        const uint2 p0 = uint2(*(device const packed_uint2*)(w0 + i));
        const uint2 p1 = uint2(*(device const packed_uint2*)(w1 + i));
        const uint2 p2 = uint2(*(device const packed_uint2*)(w2 + i));
        const uint2 p3 = uint2(*(device const packed_uint2*)(w3 + i));

        const float4 scale = float4(float(s0[g]), float(s1[g]), float(s2[g]), float(s3[g]));
        const float4 bias  = float4(float(b0[g]), float(b1[g]), float(b2[g]), float(b3[g]));

        const float4 d = float4(qdot16(p0, e0, o0, e1, o1),
                                qdot16(p1, e0, o0, e1, o1),
                                qdot16(p2, e0, o0, e1, o1),
                                qdot16(p3, e0, o0, e1, o1));

        acc = fma(scale, d, acc);
        acc = fma(bias, float4(xs), acc);
    }

    acc = simd_sum(acc);

    if (lane == 0u) {
        *(device packed_float4*)(y + row) = packed_float4(acc);
    }
}
kernel void prepare(device float*x [[buffer(0)]],device const float*features [[buffer(1)]],device const float*prefix [[buffer(2)]],device const bfloat*bias [[buffer(3)]],uint i [[thread_position_in_grid]]){
 uint j=i%(11*1024);
 x[i]=j<7168?prefix[(i/11264)*7168+j]:features[j-7168]+float(bias[j%1024]);
}
kernel void select_states(device const float*h [[buffer(0)]],device float*y [[buffer(1)]],uint i [[thread_position_in_grid]]){
 y[i]=h[(i/4096)*11264+7168+i%4096];
}
kernel void flowstep(device const float*y [[buffer(0)]],device float*z [[buffer(1)]],device const bfloat*bias [[buffer(2)]],constant float&dt [[buffer(3)]],constant uint &prompt [[buffer(4)]],uint i [[thread_index_in_threadgroup]]){
 threadgroup float coef;
 if(i==0){
   float dotp=0,sq=1e-8f;
   for(uint j=0;j<256;j++){
      float a=y[j]+float(bias[j%64]),b=y[j+256]+float(bias[j%64]);
      dotp+=a*b;sq+=b*b;
   }
   coef=dotp/sq;
 }
 threadgroup_barrier(mem_flags::mem_threadgroup);
 for(uint j=i;j<256;j+=128){
    float a=y[j]+float(bias[j%64]),b=y[j+256]+float(bias[j%64]);
    z[j]-=dt*(prompt ? 2.5f*a-1.5f*b*coef : 2*a-b*coef);
 }
}
