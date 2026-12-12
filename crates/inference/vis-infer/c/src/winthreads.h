/* Win32 subset of the pthread calls threads.c uses: mutex, condition variable, create and join. */
#ifndef TSTT_WINTHREADS_H
#define TSTT_WINTHREADS_H
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <stdlib.h>

typedef HANDLE pthread_t;
typedef SRWLOCK pthread_mutex_t;
typedef CONDITION_VARIABLE pthread_cond_t;
typedef int pthread_attr_t;

typedef struct { void *(*fn)(void *); void *arg; } tstt_win_start_t;
static DWORD WINAPI tstt_win_start(LPVOID p) {
    tstt_win_start_t s = *(tstt_win_start_t *)p;
    free(p);
    s.fn(s.arg);
    return 0;
}
static int pthread_create(pthread_t *t, const pthread_attr_t *a, void *(*fn)(void *), void *arg) {
    (void)a;
    tstt_win_start_t *s = (tstt_win_start_t *)malloc(sizeof *s);
    if (!s) return -1;
    s->fn = fn;
    s->arg = arg;
    *t = CreateThread(NULL, 0, tstt_win_start, s, 0, NULL);
    if (!*t) { free(s); return -1; }
    return 0;
}
static int pthread_join(pthread_t t, void **ret) {
    (void)ret;
    WaitForSingleObject(t, INFINITE);
    CloseHandle(t);
    return 0;
}
static int pthread_mutex_init(pthread_mutex_t *m, const void *a) { (void)a; InitializeSRWLock(m); return 0; }
static int pthread_mutex_destroy(pthread_mutex_t *m) { (void)m; return 0; }
static int pthread_mutex_lock(pthread_mutex_t *m) { AcquireSRWLockExclusive(m); return 0; }
static int pthread_mutex_unlock(pthread_mutex_t *m) { ReleaseSRWLockExclusive(m); return 0; }
static int pthread_cond_init(pthread_cond_t *c, const void *a) { (void)a; InitializeConditionVariable(c); return 0; }
static int pthread_cond_destroy(pthread_cond_t *c) { (void)c; return 0; }
static int pthread_cond_wait(pthread_cond_t *c, pthread_mutex_t *m) { SleepConditionVariableSRW(c, m, INFINITE, 0); return 0; }
static int pthread_cond_broadcast(pthread_cond_t *c) { WakeAllConditionVariable(c); return 0; }
static int pthread_cond_signal(pthread_cond_t *c) { WakeConditionVariable(c); return 0; }
#define pthread_attr_destroy(a) ((void)(a), 0)
#endif
