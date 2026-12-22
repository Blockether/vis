// One pure native tool. The host supplies only three bounded integers.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static char frame[8192];

static void read_frame(const char *op) {
    fflush(stdout);
    if (!fgets(frame, sizeof frame, stdin) || !strstr(frame, op)) exit(1);
}

static long field(const char *key) {
    const char *found = strstr(frame, key);
    if (!found) exit(2);
    char *end;
    const char *start = found + strlen(key);
    long value = strtol(start, &end, 10);
    if (end == start || (*end != ',' && *end != '}') || value < 0 || value > 1000000) exit(3);
    return value;
}

int main(void) {
    read_frame("hello");
    puts("{\"id\":1,\"value\":{\"protocol_version\":1,\"capabilities\":[]}}");
    read_frame("bind");
    puts("{\"id\":2,\"value\":{\"bound\":[\"verify_total\"]}}");
    read_frame("verify_total");
    long sum = field("\"previous\":") + field("\"increase\":");
    puts(sum == field("\"total\":") ? "{\"id\":3,\"value\":\"verified\"}" :
        "{\"id\":3,\"value\":\"mismatch\"}");
    fflush(stdout);
    return fgets(frame, sizeof frame, stdin) ? 0 : 1;
}
