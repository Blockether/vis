#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#endif
#include "d3_api.h"

#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

typedef HMODULE d3_lib;
typedef FARPROC d3_symbol;
#define D3_LLAMA "llama.dll"
#define D3_MTMD "mtmd.dll"
#define D3_PATH_SEP '\\'
#define D3_PLUGIN_PREFIX "ggml-"
#define D3_PLUGIN_SUFFIX ".dll"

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

static d3_lib lib_open(const char *path) {
    wchar_t *wide = wide_path(path);
    if (!wide) return NULL;
    // Do not search the working directory or PATH for dependencies.
    d3_lib lib = LoadLibraryExW(wide, NULL,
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

typedef void *d3_lib;
typedef void *d3_symbol;
#ifdef __APPLE__
#define D3_LLAMA "libllama.dylib"
#define D3_MTMD "libmtmd.dylib"
#else
#define D3_LLAMA "libllama.so"
#define D3_MTMD "libmtmd.so"
#endif
#define D3_PATH_SEP '/'
#define D3_PLUGIN_PREFIX "libggml-"
#define D3_PLUGIN_SUFFIX ".so"

static int is_sep(char ch) {
    return ch == '/';
}

static int path_absolute(const char *path) {
    return is_sep(path[0]);
}

static d3_lib lib_open(const char *path) {
    return dlopen(path, RTLD_NOW | RTLD_LOCAL);
}

#define lib_symbol dlsym
#define lib_close dlclose
#endif

struct d3_api d3_api;

static char *join_path(const char *dir, const char *name) {
    size_t dir_len = strlen(dir);
    size_t name_len = strlen(name) + 1;
    if (dir_len > SIZE_MAX - name_len - 1) return NULL;
    char *path = malloc(dir_len + name_len + 1);
    if (!path) return NULL;
    memcpy(path, dir, dir_len);
    if (!is_sep(path[dir_len - 1])) path[dir_len++] = D3_PATH_SEP;
    memcpy(path + dir_len, name, name_len);
    return path;
}

static d3_lib open_from(const char *dir, const char *name) {
    char *path = join_path(dir, name);
    if (!path) return NULL;
    d3_lib lib = lib_open(path);
    free(path);
    return lib;
}


#define RESOLVE(lib, ptr, name) do { \
        d3_symbol symbol = lib_symbol(lib, name); \
        _Static_assert(sizeof(symbol) == sizeof(ptr), "function pointer size"); \
        memcpy(&ptr, &symbol, sizeof(symbol)); \
    } while (0)

typedef ggml_backend_reg_t (*plugin_init_fn)(void);
typedef void (*register_fn)(ggml_backend_reg_t);

struct cpu_candidate {
    d3_lib lib;
    int score;
};

static void consider_cpu(const char *dir, const char *name, struct cpu_candidate *best) {
    const char prefix[] = D3_PLUGIN_PREFIX "cpu-";
    const char suffix[] = D3_PLUGIN_SUFFIX;
    size_t len = strlen(name);
    if (len < sizeof(prefix) + sizeof(suffix) - 1 ||
        strncmp(name, prefix, sizeof(prefix) - 1) != 0 ||
        strcmp(name + len - sizeof(suffix) + 1, suffix) != 0) return;

    d3_lib lib = open_from(dir, name);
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
    char *pattern = join_path(dir, D3_PLUGIN_PREFIX "cpu-*" D3_PLUGIN_SUFFIX);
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

static int register_plugin(d3_lib lib, register_fn reg) {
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
        !register_plugin(open_from(dir, D3_PLUGIN_PREFIX "cpu" D3_PLUGIN_SUFFIX), reg)) return 0;

    // Like the upstream loader, keep registered plugins alive for the process.
    static const char *const accelerators[] = {
        D3_PLUGIN_PREFIX "blas" D3_PLUGIN_SUFFIX,
        D3_PLUGIN_PREFIX "cuda" D3_PLUGIN_SUFFIX,
        D3_PLUGIN_PREFIX "hip" D3_PLUGIN_SUFFIX,
        D3_PLUGIN_PREFIX "metal" D3_PLUGIN_SUFFIX,
        D3_PLUGIN_PREFIX "vulkan" D3_PLUGIN_SUFFIX,
    };
    for (size_t i = 0; i < sizeof(accelerators) / sizeof(*accelerators); ++i) {
        register_plugin(open_from(dir, accelerators[i]), reg);
    }
    return 1;
}

#ifdef __APPLE__
static int load_ggml_libexec(d3_symbol symbol, register_fn reg) {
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

static int init_ggml(d3_lib llama, const char *dir) {
#ifdef _WIN32
    (void)llama;
    d3_lib ggml = open_from(dir, "ggml.dll");
    if (!ggml) return 0;
#else
    // Resolve ggml from llama's dependencies, not the process-wide namespace.
    d3_lib ggml = llama;
#endif
    __typeof__(&ggml_backend_reg_count) count;
    register_fn reg;
    RESOLVE(ggml, count, "ggml_backend_reg_count");
    RESOLVE(ggml, reg, "ggml_backend_register");
    // Prevent llama_backend_init from falling back to ggml's CWD plugin search.
    int ok = count && count() > 0;
    if (!ok && count && reg) {
        ok = load_plugins(dir, reg);
#ifdef __APPLE__
        if (!ok) ok = load_ggml_libexec(lib_symbol(ggml, "ggml_backend_reg_count"), reg);
#endif
        ok = ok && count() > 0;
    }
#ifdef _WIN32
    lib_close(ggml);
#endif
    return ok;
}

static void quiet_log(enum ggml_log_level level, const char *text, void *data) {
    (void)level;
    (void)text;
    (void)data;
}

static void load_mtmd(struct d3_api *api, const char *libdir, d3_lib llama) {
    d3_lib mtmd = open_from(libdir, D3_MTMD);
    if (!mtmd) return;
#ifndef _WIN32
    // The projector must use the same libllama instance as the text model.
    if (lib_symbol(mtmd, "llama_version") != lib_symbol(llama, "llama_version")) goto fail;
#else
    (void)llama;
#endif
    struct d3_api candidate = *api;
#define LOAD(name) do { \
        RESOLVE(mtmd, candidate.name, #name); \
        if (!candidate.name) goto fail; \
    } while (0);
    D3_MTMD_API(LOAD)
#undef LOAD
    *api = candidate;
    return;
fail:
    lib_close(mtmd);
}

int d3_load_api(const char *libdir) {
    static int loaded;
    if (!libdir || !path_absolute(libdir)) return -1;
    if (loaded) return 0;

    d3_lib llama = open_from(libdir, D3_LLAMA);
    if (!llama) return -1;

    __typeof__(&llama_version) version_fn;
    RESOLVE(llama, version_fn, "llama_version");
    const char *version = version_fn ? version_fn() : NULL;
    // The pinned headers describe the 1.1.1 ABI. Check before any by-value calls.
    if (!version || strcmp(version, "1.1.1") != 0) goto fail;


    struct d3_api api = {0};
    // dlsym and GetProcAddress return the address of the named function.
    // Copy the pointer representation to preserve its declared calling convention.
#define LOAD(lib, name) do { \
        RESOLVE(lib, api.name, #name); \
        if (!api.name) goto fail; \
    } while (0);
#define LOAD_LLAMA(name) LOAD(llama, name)
    D3_LLAMA_API(LOAD_LLAMA)
#undef LOAD_LLAMA
#undef LOAD

    ggml_log_callback previous_log;
    void *previous_data;
    api.llama_log_get(&previous_log, &previous_data);
    api.llama_log_set(quiet_log, NULL);
    if (!init_ggml(llama, libdir)) {
        api.llama_log_set(previous_log, previous_data);
        goto fail;
    }
    api.llama_backend_init();
    load_mtmd(&api, libdir, llama);
    d3_api = api;
    loaded = 1;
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
