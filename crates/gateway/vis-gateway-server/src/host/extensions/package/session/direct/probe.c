// Synthetic native worker. Files count real starts independently of protocol replies.
#ifdef __linux__
#define _GNU_SOURCE
#include <pthread.h>
#else
#include <sys/sysctl.h>
#endif
#include <sys/file.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static char line[8192];
static void receive(const char *expected) {
    fflush(stdout);
    if (!fgets(line, sizeof line, stdin) || !strstr(line, expected)) exit(2);
}

static void mark(const char *name) {
    int fd = open(name, O_CREAT | O_EXCL | O_WRONLY, 0600);
    if (fd < 0) exit(3);
    close(fd);
}

// Query only the synthetic sibling whose PID the test supplies.
static int can_read(int pid) {
    if (pid <= 0) exit(11);
#ifdef __linux__
    char path[64], data[65536];
    snprintf(path, sizeof path, "/proc/%d/environ", pid);
    int fd = open(path, O_RDONLY);
    if (fd < 0) return errno == ENOENT ? 0 : 3;
    ssize_t size = read(fd, data, sizeof data);
    close(fd);
    return size > 0 && memmem(data, size, "PROBE_TOKEN=synthetic", 21) ? 1 : 2;
#else
    int mib[] = {CTL_KERN, KERN_PROCARGS2, pid};
    char data[65536];
    size_t size = sizeof data;
    if (sysctl(mib, 3, data, &size, NULL, 0) == 0)
        return memmem(data, size, "PROBE_TOKEN=synthetic", 21) ? 1 : 2;
    return errno == EPERM || errno == EACCES ? 0 : 3;
#endif
}

#ifdef __linux__
static void *unexpected_thread(void *arg) {
    return arg;
}
#endif

int main(int argc, char **argv, char **env) {
    if (argc == 2) return getchar() == EOF ? 0 : 12;
    if (argc == 3) return can_read(atoi(argv[2])) == 1 ? 0 : 13;
    mark("started");
    if (argc != 1 || env[0]) return 4;
    for (int i = 3; i < 256; i++) if (fcntl(i, F_GETFD) != -1) return 5;
#ifdef __linux__
    if (open("../secret", O_RDONLY) >= 0 || errno != ENOENT) return 6;
    if (open("../outside", O_CREAT | O_WRONLY, 0600) >= 0 || errno != EROFS) return 7;
#else
    if (open("../secret", O_RDONLY) >= 0 || errno != EPERM) return 6;
    if (open("../outside", O_CREAT | O_WRONLY, 0600) >= 0 || errno != EPERM) return 7;
#endif
    pid_t pid = fork();
    if (!pid) { mark("child"); _exit(8); }
    if (pid != -1 || errno != EPERM) return 9;
#ifdef __linux__
    pthread_t thread;
    if (pthread_create(&thread, NULL, unexpected_thread, NULL) != EPERM) return 18;
#endif
    execl("/bin/sh", "sh", "-c", ": >shell", (char *)0);
#ifdef __linux__
    if (errno != ENOENT) return 10;
#else
    if (errno != EPERM && errno != EACCES) return 10;
#endif
    mark("confined");
    receive("hello");
    if (strstr(line, "stall")) {
        sleep(1);
        while (getchar() != EOF) {}
        return 0;
    }
    puts("{\"id\":1,\"value\":{\"protocol_version\":1,\"capabilities\":[]}}");
    receive("bind");
    mark("binding");
    if (strstr(line, "canary") || strstr(line, "prompt") || strstr(line, "environment") ||
        strstr(line, "source_dir") || strstr(line, "private-tool")) return 15;
#ifdef EXTRA_BINDING
    puts("{\"id\":2,\"value\":{\"bound\":[\"echo\",\"private-tool\"]}}");
#else
    puts("{\"id\":2,\"value\":{\"bound\":[\"echo\"]}}");
#endif
    receive("echo");
    if (strstr(line, "canary") || strstr(line, "private-tool")) return 16;
    int direct = strstr(line, "\"direct\"") != NULL;
    mark("called");
    char *field = strstr(line, "\"pid\":");
    if (!field) return 14;
    int result = can_read(atoi(field + 6));
    if (result != 0) return 14;
    // Only the worker owns this lock. The test observes exit independently
    // of dispatch status or a host cancellation acknowledgement.
    if (direct) {
        int alive = open("running", O_CREAT | O_EXCL | O_RDWR, 0600);
        if (alive < 0 || flock(alive, LOCK_EX) != 0) return 17;
    }
    mark("private");
    // The host can revoke after a real tool start, before any response.
    if (direct) {
        while (access("release", F_OK) != 0) usleep(1000);
        if (access("late", F_OK) == 0) {
            puts("{\"id\":3,\"value\":\"done\"}");
            fflush(stdout);
            mark("effect");
            return 0;
        }
    }
    if (strstr(line, "private_id")) {
        puts("{\"id\":3,\"value\":91347}");
        fflush(stdout);
        return fgets(line, sizeof line, stdin) ? 0 : 1;
    }
    const char *services[] = {"host-exec", "shell", "background", "mcp", "extension", "fs.read"};
    for (int i = 0; i < 6; i++) {
        printf("{\"id\":%d,\"op\":\"host_call\",\"call\":\"%s\",\"service\":\"%s\",\"payload\":{}}\n", i+1, direct ? "direct" : "probe", services[i]);
        receive("tool_not_bound");
    }
    puts("{\"id\":3,\"value\":\"done\"}");
    fflush(stdout);
    return fgets(line, sizeof line, stdin) ? 0 : 1;
}
