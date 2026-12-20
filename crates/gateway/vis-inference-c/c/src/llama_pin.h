#pragma once

// On macOS GGML installs a process-wide terminate handler before we check
// the llama ABI. Unloading it leaves a dangling handler and retries can abort.
// LLAMA_INIT serializes probes. Keep one reference per image per loader.
static void pin_rejected_llama(void *handle) {
    struct image {
        void *handle;
        struct image *next;
    };
    static struct image *images;
    for (struct image *it = images; it; it = it->next) {
        if (it->handle == handle) {
            dlclose(handle);
            return;
        }
    }
    struct image *entry = malloc(sizeof(*entry));
    if (!entry) return; // Even on allocation failure the handler must stay mapped.
    *entry = (struct image){handle, images};
    images = entry;
}
