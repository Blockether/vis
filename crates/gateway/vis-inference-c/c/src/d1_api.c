#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif
#include "d1_api.h"

#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

typedef HMODULE d1_lib;
typedef FARPROC d1_symbol;
#define D1_LLAMA "llama.dll"
#define D1_MTMD "mtmd.dll"
#define D1_PATH_SEP '\\'
#define D1_PLUGIN_PREFIX "ggml-"
#define D1_PLUGIN_SUFFIX ".dll"

static int is_sep(char ch) {
    return ch == '\\' || ch == '/';
}

static int drive_absolute(const char *path) {
    char drive = path[0];
    return ((drive >= 'A' && drive <= 'Z') || (drive >= 'a' && drive <= 'z')) &&
           path[1] == ':' && is_sep(path[2]);
}

static int unc_absolute(const char *path) {
    // A UNC path names both a server and a share.
    if (!*path || is_sep(*path)) return 0;
    while (*path && !is_sep(*path)) ++path;
    return *path && path[1] && !is_sep(path[1]);
}

static int path_absolute(const char *path) {
    if (drive_absolute(path)) return 1;
    if (!is_sep(path[0]) || !is_sep(path[1])) return 0;
    if (strncmp(path, "\\\\?\\", 4) == 0) {
        path += 4;
        return drive_absolute(path) ||
               (_strnicmp(path, "UNC\\", 4) == 0 && unc_absolute(path + 4));
    }
    if ((path[2] == '.' || path[2] == '?') && is_sep(path[3])) return 0;
    return unc_absolute(path + 2);
}

static wchar_t *wide_path(const char *path) {
    int len = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, NULL, 0);
    if (!len || (size_t)len > SIZE_MAX / sizeof(wchar_t)) return NULL;
    wchar_t *wide = malloc((size_t)len * sizeof(*wide));
    if (!wide) return NULL;
    if (MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, wide, len)) return wide;
    free(wide);
    return NULL;
}

static d1_lib lib_open(const char *path) {
    wchar_t *wide = wide_path(path);
    if (!wide) return NULL;
    // Do not search the working directory or PATH for dependencies.
    d1_lib lib = LoadLibraryExW(wide, NULL,
                               LOAD_LIBRARY_SEARCH_DLL_LOAD_DIR | LOAD_LIBRARY_SEARCH_SYSTEM32);
    free(wide);
    return lib;
}

#define lib_symbol GetProcAddress
#define lib_close FreeLibrary
#else
#include <dirent.h>
#include <dlfcn.h>
#ifdef __APPLE__
#include "llama_pin.h"
#endif

typedef void *d1_lib;
typedef void *d1_symbol;
#ifdef __APPLE__
#define D1_LLAMA "libllama.dylib"
#define D1_MTMD "libmtmd.dylib"
#else
#define D1_LLAMA "libllama.so"
#define D1_MTMD "libmtmd.so"
#endif
#define D1_PATH_SEP '/'
#define D1_PLUGIN_PREFIX "libggml-"
#define D1_PLUGIN_SUFFIX ".so"

static int is_sep(char ch) {
    return ch == '/';
}

static int path_absolute(const char *path) {
    return is_sep(path[0]);
}

static d1_lib lib_open(const char *path) {
    return dlopen(path, RTLD_NOW | RTLD_LOCAL);
}

#define lib_symbol dlsym
#define lib_close dlclose
#endif

struct d1_api d1_api;

static char *join_path(const char *dir, const char *name) {
    size_t dir_len = strlen(dir);
    size_t name_len = strlen(name) + 1;
    if (dir_len > SIZE_MAX - name_len - 1) return NULL;
    char *path = malloc(dir_len + name_len + 1);
    if (!path) return NULL;
    memcpy(path, dir, dir_len);
    if (!is_sep(path[dir_len - 1])) path[dir_len++] = D1_PATH_SEP;
    memcpy(path + dir_len, name, name_len);
    return path;
}

static d1_lib open_from(const char *dir, const char *name) {
    char *path = join_path(dir, name);
    if (!path) return NULL;
    d1_lib lib = lib_open(path);
    free(path);
    return lib;
}


#define RESOLVE(lib, ptr, name) do { \
        d1_symbol symbol = lib_symbol(lib, name); \
        _Static_assert(sizeof(symbol) == sizeof(ptr), "function pointer size"); \
        memcpy(&ptr, &symbol, sizeof(symbol)); \
    } while (0)

typedef ggml_backend_reg_t (*plugin_init_fn)(void);
typedef void (*register_fn)(ggml_backend_reg_t);

struct cpu_candidate {
    d1_lib lib;
    int score;
};

static void consider_cpu(const char *dir, const char *name, struct cpu_candidate *best) {
    const char prefix[] = D1_PLUGIN_PREFIX "cpu-";
    const char suffix[] = D1_PLUGIN_SUFFIX;
    size_t len = strlen(name);
    if (len < sizeof(prefix) + sizeof(suffix) - 1 ||
        strncmp(name, prefix, sizeof(prefix) - 1) != 0 ||
        strcmp(name + len - sizeof(suffix) + 1, suffix) != 0) return;

    d1_lib lib = open_from(dir, name);
    if (!lib) return;
    int (*score_fn)(void);
    RESOLVE(lib, score_fn, "ggml_backend_score");
    int score = score_fn ? score_fn() : 0;
    if (score > best->score) {
        if (best->lib) lib_close(best->lib);
        best->lib = lib;
        best->score = score;
    } else {
        lib_close(lib);
    }
}

static struct cpu_candidate find_cpu(const char *dir) {
    struct cpu_candidate best = {0};
#ifdef _WIN32
    char *pattern = join_path(dir, D1_PLUGIN_PREFIX "cpu-*" D1_PLUGIN_SUFFIX);
    if (!pattern) return best;
    wchar_t *wide = wide_path(pattern);
    free(pattern);
    if (!wide) return best;
    WIN32_FIND_DATAW entry;
    HANDLE files = FindFirstFileW(wide, &entry);
    free(wide);
    if (files == INVALID_HANDLE_VALUE) return best;
    do {
        char name[4 * MAX_PATH];
        if (!(entry.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) &&
            WideCharToMultiByte(CP_UTF8, WC_ERR_INVALID_CHARS, entry.cFileName, -1,
                                name, sizeof(name), NULL, NULL)) {
            consider_cpu(dir, name, &best);
        }
    } while (FindNextFileW(files, &entry));
    FindClose(files);
#else
    DIR *files = opendir(dir);
    if (!files) return best;
    struct dirent *entry;
    while ((entry = readdir(files))) consider_cpu(dir, entry->d_name, &best);
    closedir(files);
#endif
    return best;
}

static int register_plugin(d1_lib lib, register_fn reg) {
    if (!lib) return 0;
    plugin_init_fn init;
    RESOLVE(lib, init, "ggml_backend_init");
    ggml_backend_reg_t backend = init ? init() : NULL;
    if (backend) {
        reg(backend);
        return 1;
    }
    lib_close(lib);
    return 0;
}

static int load_plugins(const char *dir, register_fn reg) {
    struct cpu_candidate cpu = find_cpu(dir);
    if (!register_plugin(cpu.lib, reg) &&
        !register_plugin(open_from(dir, D1_PLUGIN_PREFIX "cpu" D1_PLUGIN_SUFFIX), reg)) return 0;

    // Like the upstream loader, keep registered plugins alive for the process.
    static const char *const accelerators[] = {
        D1_PLUGIN_PREFIX "blas" D1_PLUGIN_SUFFIX,
        D1_PLUGIN_PREFIX "cuda" D1_PLUGIN_SUFFIX,
        D1_PLUGIN_PREFIX "hip" D1_PLUGIN_SUFFIX,
        D1_PLUGIN_PREFIX "metal" D1_PLUGIN_SUFFIX,
        D1_PLUGIN_PREFIX "vulkan" D1_PLUGIN_SUFFIX,
    };
    for (size_t i = 0; i < sizeof(accelerators) / sizeof(*accelerators); ++i) {
        register_plugin(open_from(dir, accelerators[i]), reg);
    }
    return 1;
}

#ifdef __APPLE__
static int load_ggml_libexec(d1_symbol symbol, register_fn reg) {
    // Homebrew ships plugins next to the library's lib directory, not beside llama.
    Dl_info info;
    if (!dladdr(symbol, &info) || !info.dli_fname || !path_absolute(info.dli_fname)) return 0;
    const char *slash = strrchr(info.dli_fname, '/');
    if (!slash) return 0;
    size_t len = (size_t)(slash - info.dli_fname);
    const char suffix[] = "/../libexec";
    char *dir = malloc(len + sizeof(suffix));
    if (!dir) return 0;
    memcpy(dir, info.dli_fname, len);
    memcpy(dir + len, suffix, sizeof(suffix));
    int ok = load_plugins(dir, reg);
    free(dir);
    return ok;
}
#endif

static d1_lib loaded_llama;
static __typeof__(&ggml_backend_dev_count) dev_count;
static __typeof__(&ggml_backend_dev_get) dev_get;
static __typeof__(&ggml_backend_dev_backend_reg) dev_reg;
static __typeof__(&ggml_backend_reg_name) reg_name;

const char *d1_device(size_t index) {
    if (index >= dev_count()) return NULL;
    ggml_backend_dev_t dev = dev_get(index);
    ggml_backend_reg_t backend = dev ? dev_reg(dev) : NULL;
    return backend ? reg_name(backend) : NULL;
}

static int init_ggml(d1_lib llama, const char *dir, bool *gpu) {
#ifdef _WIN32
    (void)llama;
    d1_lib ggml = open_from(dir, "ggml.dll");
    if (!ggml) return 0;
    d1_lib base = open_from(dir, "ggml-base.dll");
#else
    // Resolve ggml from llama's dependencies, not the process-wide namespace.
    d1_lib ggml = llama, base = llama;
#endif
    __typeof__(&ggml_backend_reg_count) count;
    __typeof__(&ggml_backend_dev_by_type) by_type;
    RESOLVE(ggml, by_type, "ggml_backend_dev_by_type");
    RESOLVE(ggml, dev_count, "ggml_backend_dev_count");
    RESOLVE(ggml, dev_get, "ggml_backend_dev_get");
    RESOLVE(base ? base : ggml, dev_reg, "ggml_backend_dev_backend_reg");
    RESOLVE(base ? base : ggml, reg_name, "ggml_backend_reg_name");
    register_fn reg;
    RESOLVE(ggml, count, "ggml_backend_reg_count");
    RESOLVE(ggml, reg, "ggml_backend_register");
    // Prevent llama_backend_init from falling back to ggml's CWD plugin search.
    int ok = count && by_type && dev_count && dev_get && dev_reg && reg_name;
    if (ok && !by_type(GGML_BACKEND_DEVICE_TYPE_CPU) && reg) {
        ok = load_plugins(dir, reg);
#ifdef __APPLE__
        if (!ok) ok = load_ggml_libexec(lib_symbol(ggml, "ggml_backend_reg_count"), reg);
#endif
    }
    // A GPU or BLAS registry alone is not enough for llama.cpp.
    ok = ok && count() > 0 && by_type(GGML_BACKEND_DEVICE_TYPE_CPU);
    *gpu = ok && (by_type(GGML_BACKEND_DEVICE_TYPE_GPU) || by_type(GGML_BACKEND_DEVICE_TYPE_IGPU));
#ifdef _WIN32
    if (!ok && base) lib_close(base);
    if (!ok) lib_close(ggml);
#endif
    return ok;
}

static void quiet_log(enum ggml_log_level level, const char *text, void *data) {
    (void)level;
    (void)text;
    (void)data;
}

int d1_load_api(const char *libdir, bool generate) {
    static bool loaded, generation;
    if (!libdir || !path_absolute(libdir)) return -1;
    if (loaded) return generate && !generation ? -1 : 0;

    d1_lib llama = open_from(libdir, D1_LLAMA);
    if (!llama) return -1;
    __typeof__(&llama_version) version_fn;
    RESOLVE(llama, version_fn, "llama_version");
    const char *version = version_fn ? version_fn() : NULL;
    // The pinned headers describe the 1.1.1 ABI. Check before any by-value calls.
    if (!version || strcmp(version, "1.1.1") != 0) goto fail;

    struct d1_api api = {0};
#define LOAD(name) RESOLVE(llama, api.name, #name);
    D1_LLAMA_API(LOAD)
    GENERATE_API(LOAD)
#undef LOAD
#define REQUIRE(name) if (!api.name) goto fail;
    D1_LLAMA_API(REQUIRE)
#undef REQUIRE
#define AVAILABLE(name) && api.name
    generation = true GENERATE_API(AVAILABLE);
#undef AVAILABLE
    if (generate && !generation) goto fail;

    ggml_log_callback previous_log;
    void *previous_data;
    api.llama_log_get(&previous_log, &previous_data);
    api.llama_log_set(quiet_log, NULL);
    if (!init_ggml(llama, libdir, &api.gpu)) {
        api.llama_log_set(previous_log, previous_data);
        goto fail;
    }
    api.llama_backend_init();
    loaded_llama = llama;
    d1_api = api;
    loaded = true;
    // Successful handles are kept open for the process lifetime.
    return 0;

fail:
#ifdef __APPLE__
    pin_rejected_llama(llama);
#else
    lib_close(llama);
#endif
    return -1;
}

// Only publish media slots, never overwrite a live text model's function pointers.
bool d1_load_media(const char *libdir, bool generate) {
    static bool loaded, generation;
    if (!libdir || !path_absolute(libdir)) return false;
    if (loaded) return !generate || generation;
    d1_lib mtmd = open_from(libdir, D1_MTMD);
    if (!mtmd) return false;
#ifndef _WIN32
    // Passing a context between different copies of libllama is unsafe.
    if (lib_symbol(mtmd, "llama_version") != lib_symbol(loaded_llama, "llama_version")) goto fail;
#endif
    struct d1_api api = {0};
#define LOAD(name) RESOLVE(mtmd, api.name, #name);
    D1_MTMD_API(LOAD)
    GENERATE_MTMD_API(LOAD)
#undef LOAD
#define REQUIRE(name) if (!api.name) goto fail;
    D1_MTMD_API(REQUIRE)
#undef REQUIRE
#define AVAILABLE(name) && api.name
    generation = true GENERATE_MTMD_API(AVAILABLE);
#undef AVAILABLE
    if (generate && !generation) goto fail;
    api.mtmd_helper_log_set(quiet_log, NULL);
#define PUBLISH(name) d1_api.name = api.name;
    D1_MTMD_API(PUBLISH)
    GENERATE_MTMD_API(PUBLISH)
#undef PUBLISH
    loaded = true;
    return true;

fail:
    lib_close(mtmd);
    return false;
}
