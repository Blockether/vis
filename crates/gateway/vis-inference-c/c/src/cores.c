/* Counts physical cores, so that the caller can choose a thread count. A second hardware thread of a core adds little
 * to dense integer products, and a slow core holds up the end of each parallel job. */
#include "tstt.h"

#if defined(__APPLE__)
#include <stddef.h>
#include <sys/sysctl.h>
#ifdef TSTT_SME
#include "cpu_arm64.h"
#endif
static int number(const char *name) {
    int v = 0;
    size_t n = sizeof v;
    return sysctlbyname(name, &v, &n, NULL, 0) == 0 ? v : 0;
}
void tstt_cores(int *fast, int *all, int *matrix) {
    *all = number("hw.physicalcpu");
    *fast = number("hw.perflevel0.physicalcpu"); /* level 0 is the fastest; an Intel Mac has no levels */
    if (*fast < 1) *fast = *all;
#ifdef TSTT_SME
    *matrix = cpu_has_sme2();
#else
    *matrix = 0;
#endif
}

#elif defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#include <stdlib.h>
typedef SYSTEM_LOGICAL_PROCESSOR_INFORMATION_EX core_t;
void tstt_cores(int *fast, int *all, int *matrix) {
    DWORD size = 0;
    int best = -1;
    *fast = *all = *matrix = 0;
    GetLogicalProcessorInformationEx(RelationProcessorCore, NULL, &size);
    char *info = (char *)malloc(size ? size : 1);
    if (info && GetLogicalProcessorInformationEx(RelationProcessorCore, (core_t *)(void *)info, &size))
        for (DWORD at = 0; at < size;) { /* one record per core; a higher class is a faster core */
            const core_t *core = (const core_t *)(const void *)(info + at);
            const int speed = core->Processor.EfficiencyClass;
            if (speed > best) best = speed, *fast = 0;
            *fast += speed == best;
            ++*all;
            at += core->Size;
        }
    free(info);
}

#elif defined(__linux__)
#include <stdio.h>
#include <unistd.h>
#define SYSFS "/sys/devices/"
/* The first number in a file of one CPU, or `missing`. */
static int cpu_file(const char *file, int cpu, int missing) {
    char path[96];
    int v = missing;
    snprintf(path, sizeof path, SYSFS "system/cpu/cpu%d/%s", cpu, file);
    FILE *f = fopen(path, "r");
    if (!f) return missing;
    if (fscanf(f, "%d", &v) != 1) v = missing;
    fclose(f);
    return v;
}
/* Whether the list of performance cores of a hybrid Intel CPU ("0-7,16") holds cpu. Other CPUs have no such list. */
static int performance_core(int cpu) {
    FILE *f = fopen(SYSFS "cpu_core/cpus", "r");
    if (!f) return 1;
    int from, to, found = 0;
    while (!found && fscanf(f, "%d", &from) == 1) {
        int next = fgetc(f);
        to = from;
        if (next == '-') {
            if (fscanf(f, "%d", &to) != 1) break;
            next = fgetc(f);
        }
        found = from <= cpu && cpu <= to;
        if (next != ',') break;
    }
    fclose(f);
    return found;
}
void tstt_cores(int *fast, int *all, int *matrix) {
    const int cpus = (int)sysconf(_SC_NPROCESSORS_CONF);
    int most = 0;
    *fast = *all = *matrix = 0;
    for (int i = 0; i < cpus; i++) { /* arm64 tells the capacity of a core: 1024 for the fastest */
        const int capacity = cpu_file("cpu_capacity", i, 1024);
        if (capacity > most) most = capacity;
    }
    for (int i = 0; i < cpus; i++) {
        if (cpu_file("topology/thread_siblings_list", i, -1) != i) continue; /* off, or a second thread of a core */
        ++*all;
        *fast += 2 * cpu_file("cpu_capacity", i, 1024) >= most && performance_core(i);
    }
}

#else
void tstt_cores(int *fast, int *all, int *matrix) { *fast = *all = *matrix = 0; }
#endif
