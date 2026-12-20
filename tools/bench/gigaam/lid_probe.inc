/* Private single-stream probe. Configure once, reset on each utterance. */
static float lid_weights[1025];
static double lid_sum[1024];
static int lid_steps;
static int lid_enabled;
static unsigned lid_mask;
static int lid_choice;
int lid_route(void) { return lid_choice; }
void lid_begin(const float *weights, unsigned mask) {
    lid_mask = mask;
    lid_choice = 0;
    lid_enabled = weights != NULL;
    if (!lid_enabled) return;
    lid_steps = 0;
    memset(lid_sum, 0, sizeof lid_sum);
    memcpy(lid_weights, weights, sizeof lid_weights);
}
static int lid_pick(const float *x, int rows) {
    if (lid_steps >= 4 || rows != 8) return 0;
    if (!(lid_mask & (1u << lid_steps++))) return 0;
    for (int t = 0; t < rows; t++) {
        const float *row = x + 1024 * t;
        double ss = 0;
        for (int j = 0; j < 1024; j++) ss += (double)row[j] * row[j];
        const double inv = 1.0 / fmax(sqrt(ss), 1e-8);
        for (int j = 0; j < 1024; j++) lid_sum[j] += row[j] * inv;
    }
    double v = 0, ss = 0;
    for (int j = 0; j < 1024; j++) {
        ss += lid_sum[j] * lid_sum[j];
        v += lid_weights[j] * lid_sum[j];
    }
    v = v / fmax(sqrt(ss), 1e-8) + lid_weights[1024];
    if (fabs(v) < log(4.0)) return 0;
    lid_choice = v > 0 ? 1 : -1;
    return lid_choice;
}
