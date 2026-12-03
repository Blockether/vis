# Software factory on AWS Lambda. One clean image for every function of the stack.
# There is no AWS Lambda base image and no Lambda adapter: the embedded Python of Vis is
# the Lambda custom runtime, and durable/lambda_runtime.py speaks the Lambda Runtime API.
# Build for linux/arm64.
#
# Each download has a hash. The base image has a digest. Each file that curl downloads
# has a SHA-256, each Python package has a hash and each extension has a Git commit.
# The digest also sets the Amazon Linux release, and dnf reads only the repository of
# that release. requirements/rpm.lock has the header SHA-256 of each installed RPM, and
# the build stops when one differs. After a new base digest, write the lock again:
#   rpm -qa --qf '%{NEVRA} %{SHA256HEADER}\n' | LC_ALL=C sort
# Vis comes from one commit: VIS_COMMIT names the beta build of that commit, the two
# SHA-256 values are its engine and its web app, and the build stops when the engine
# reports another commit. To move to another commit, change VIS_COMMIT, its two
# checksums, the revision in extensions.yml and requirements/site.* together.
FROM public.ecr.aws/amazonlinux/amazonlinux:2023@sha256:5c6ed3b38335b2aa424a045f1e564c8c508409ead0ff3f8bf5e62c31b94082cb
ARG VIS_COMMIT=7404a87020398d1c5ee2c70b5eabf647adbf2a30
ARG VIS_AGENT_SHA256=b60ee0eed36c77ea7ae34901ca2f0d9eaeec09f38ac734152564b8e362bfc9f3
ARG VIS_WEB_SHA256=9fb0b6757f645d7236fa07f61b4b1effefb579a7183d10800c5880f8933c3e0a
# The speech-to-text model of Vis web: NVIDIA Parakeet TDT 0.6B v3 (CC BY 4.0), from the
# Vis asset pack. resources/vis-models/manifest.json of Vis has the address and the hash.
ARG PARAKEET_URL=https://github.com/Blockether/vis/releases/download/assets-pack/parakeet-asr-onnx.tar.bz2
ARG PARAKEET_SHA256=5793d0fd397c5778d2cf2126994d58e9d56b1be7c04d13c7a15bb1b4eafb16bf
# git serves the repository functions and fetches the extensions. clang builds native
# Python packages. Python 3.13 is the interpreter of the project. The image holds its
# packages (music21, pytest and ruff), because a worker has no internet.
COPY requirements/ /opt/requirements/
RUN dnf install -y git tar gzip findutils clang openssh-clients python3.13 python3.13-pip && dnf clean all \
 && rpm -qa --qf '%{NEVRA} %{SHA256HEADER}\n' | LC_ALL=C sort > /tmp/rpm.now \
 && ! grep -vxFf /opt/requirements/rpm.lock /tmp/rpm.now && ! grep -vxFf /tmp/rpm.now /opt/requirements/rpm.lock && rm /tmp/rpm.now \
 && python3.13 -m pip install --no-cache-dir --require-hashes -r /opt/requirements/project.txt && ln -s /usr/bin/python3.13 /usr/local/bin/python3 \
 && python3.13 -c "import music21; print('music21', music21.__version__)"
# The model is in the image, because a worker has no internet. Vis reads it from
# VIS_SPEECH_MODELS_DIR and loads it at the first recording.
ENV VIS_SPEECH_MODELS_DIR=/opt/vis-models
RUN curl -fsSL -o /tmp/parakeet.tar.bz2 "$PARAKEET_URL" \
 && printf '%s  %s\n' "${PARAKEET_SHA256}" /tmp/parakeet.tar.bz2 | sha256sum -c - \
 && python3.13 -c "import tarfile; tarfile.open('/tmp/parakeet.tar.bz2').extractall('$VIS_SPEECH_MODELS_DIR', filter='data')" \
 && rm /tmp/parakeet.tar.bz2 && chmod -R a+rX "$VIS_SPEECH_MODELS_DIR" \
 && test -f "$VIS_SPEECH_MODELS_DIR/sherpa-onnx-nemo-parakeet-tdt-0.6b-v3-int8/encoder.int8.onnx"
RUN base=https://github.com/Blockether/vis/releases/download/beta-${VIS_COMMIT} \
 && curl -fsSL -o /tmp/agent.tar.gz "$base/vis-agent-linux-arm64.tar.gz" && curl -fsSL -o /tmp/web.tar.gz "$base/vis-web.tar.gz" \
 && printf '%s  %s\n' "${VIS_AGENT_SHA256}" /tmp/agent.tar.gz "${VIS_WEB_SHA256}" /tmp/web.tar.gz | sha256sum -c - \
 && mkdir -p /opt/vis && tar xzf /tmp/agent.tar.gz -C /opt/vis && tar xzf /tmp/web.tar.gz -C /opt && rm /tmp/agent.tar.gz /tmp/web.tar.gz \
 && test "$(cut -d' ' -f2 /opt/vis/vis-agent-native.build)" = "${VIS_COMMIT}" && /opt/vis/vis-agent --version
# Lambda can write only /tmp and runs as a user without root. Install the extensions,
# the Vis SDK and their bytecode in the image, and let every user read them.
ENV VIS_EXTENSIONS_DIR=/opt/vis-extensions VIS_PYTHON_PYCACHE_PREFIX=/opt/vis-pycache \
    VIS_PYTHON=/opt/vis/vis-agent-python/python/bin/python3 VIS_WEB_DIR=/opt/vis-web
COPY extensions.yml /opt/vis-build/.vis/config.yml
# The Vis SDK is the `vis-agent` package of the same version as the engine.
RUN HOME=/opt/vis-build /opt/vis/vis-agent extension sync --global --trust \
 && version=$(cut -d' ' -f1 /opt/vis/vis-agent-native.build) \
 && grep -q "^vis-agent==$version " /opt/requirements/site.txt \
 && $VIS_PYTHON -m pip install --no-cache-dir --require-hashes --target /opt/durable/site -r /opt/requirements/site.txt \
 && { $VIS_PYTHON -I -X pycache_prefix="$VIS_PYTHON_PYCACHE_PREFIX" \
    -m compileall -q -j 0 -x '/python3\.[0-9]+/(test|idlelib|tkinter|turtledemo)/' /opt/vis/vis-agent-python/python/lib "$VIS_EXTENSIONS_DIR" /opt/durable/site >/dev/null || true; } \
 && ln -s /tmp/pycache "$VIS_PYTHON_PYCACHE_PREFIX/tmp" \
 && chmod -R a+rX "$VIS_EXTENSIONS_DIR" "$VIS_PYTHON_PYCACHE_PREFIX" /opt/durable \
 && rm -rf /opt/vis-build
ENV PYTHONPATH=/opt/durable:/opt/durable/site \
    PYTHONUNBUFFERED=1 PYTHONDONTWRITEBYTECODE=1
RUN $VIS_PYTHON -c "import boto3; from blockether.vis.engine import Agent, GatewayClient; print('sdk ok')"
COPY vendor.sh /opt/vendor.sh
RUN sh /opt/vendor.sh /opt/durable/vendor && rm /opt/vendor.sh
COPY known_hosts /opt/durable/known_hosts
COPY workflows/ /opt/durable/workflows/
COPY extension/ /opt/vis-extensions/
COPY web/ /opt/durable/web/
COPY durable/ /opt/durable/durable/
ENTRYPOINT ["/opt/vis/vis-agent-python/python/bin/python3", "-m", "durable"]
