#include <jni.h>
#include <string.h>
#include "vis_transcribe.h"

#define JNI(name) Java_dev_vis_transcribe_VisTranscribe_##name

// Java passes NUL-terminated UTF-8. JNI's modified UTF-8 cannot represent all paths.
static jbyteArray result(JNIEnv *env, char *json) {
    jbyteArray bytes = NULL;
    if (!(*env)->ExceptionCheck(env)) {
        jsize size = (jsize)strlen(json);
        bytes = (*env)->NewByteArray(env, size);
        if (bytes) (*env)->SetByteArrayRegion(env, bytes, 0, size, (jbyte *)json);
    }
    vis_transcribe_free(json);
    return bytes;
}

JNIEXPORT jbyteArray JNICALL JNI(models)(JNIEnv *env, jclass cls, jbyteArray dir, jlongArray out) {
    jbyte *path = (*env)->GetByteArrayElements(env, dir, NULL);
    if (!path) return NULL;
    VisTranscriber *handle = NULL;
    char *json = out ? vis_transcribe_open((char *)path, &handle) : vis_transcribe_status((char *)path);
    (*env)->ReleaseByteArrayElements(env, dir, path, JNI_ABORT);
    jbyteArray bytes = result(env, json);
    if (out && handle) {
        jlong value = (jlong)(intptr_t)handle;
        if (!(*env)->ExceptionCheck(env)) (*env)->SetLongArrayRegion(env, out, 0, 1, &value);
        if ((*env)->ExceptionCheck(env)) vis_transcribe_close(handle);
    }
    return bytes;
}

typedef struct {
    JNIEnv *env;
    jobject callback;
    jmethodID report;
    VisTranscriber *handle;
} Progress;

static void report(void *context, uint32_t percent) {
    Progress *p = context;
    JNIEnv *env = p->env;
    if ((*env)->ExceptionCheck(env)) return;
    (*env)->CallVoidMethod(env, p->callback, p->report, (jint)percent);
    if ((*env)->ExceptionCheck(env)) vis_transcribe_cancel(p->handle);
}

JNIEXPORT jbyteArray JNICALL JNI(decode)(JNIEnv *env, jclass cls, jlong id, jbyteArray path,
        jfloatArray pcm, jbyteArray language, jbyteArray mode, jobject callback) {
    VisTranscriber *handle = (VisTranscriber *)(intptr_t)id;
    Progress progress = {env, callback, NULL, handle};
    if (callback) {
        jclass type = (*env)->GetObjectClass(env, callback);
        if (!type) return NULL;
        progress.report = (*env)->GetMethodID(env, type, "report", "(I)V");
        if (!progress.report) return NULL;
    }
    VisProgress notify = callback ? report : NULL;
    jbyte *lang = (*env)->GetByteArrayElements(env, language, NULL);
    if (!lang) return NULL;
    jbyte *style = (*env)->GetByteArrayElements(env, mode, NULL);
    char *json = NULL;
    if (style && path) {
        jbyte *file = (*env)->GetByteArrayElements(env, path, NULL);
        if (file) {
            json = vis_transcribe_wav(handle, (char *)file, (char *)lang, (char *)style, notify, &progress);
            (*env)->ReleaseByteArrayElements(env, path, file, JNI_ABORT);
        }
    } else if (style) {
        jsize count = (*env)->GetArrayLength(env, pcm);
        jfloat *samples = (*env)->GetFloatArrayElements(env, pcm, NULL);
        if (samples) {
            json = vis_transcribe_pcm(handle, samples, count, (char *)lang, (char *)style, notify, &progress);
            (*env)->ReleaseFloatArrayElements(env, pcm, samples, JNI_ABORT);
        }
    }
    if (style) (*env)->ReleaseByteArrayElements(env, mode, style, JNI_ABORT);
    (*env)->ReleaseByteArrayElements(env, language, lang, JNI_ABORT);
    return json ? result(env, json) : NULL;
}

JNIEXPORT jbyteArray JNICALL JNI(start)(JNIEnv *env, jclass cls, jlong id, jbyteArray language,
        jbyteArray mode, jint silence) {
    jbyte *lang = (*env)->GetByteArrayElements(env, language, NULL);
    if (!lang) return NULL;
    char *json = NULL;
    jbyte *style = (*env)->GetByteArrayElements(env, mode, NULL);
    if (style) {
        json = vis_transcribe_live_start((VisTranscriber *)(intptr_t)id, (char *)lang, (char *)style, (uint32_t)silence);
        (*env)->ReleaseByteArrayElements(env, mode, style, JNI_ABORT);
    }
    (*env)->ReleaseByteArrayElements(env, language, lang, JNI_ABORT);
    return json ? result(env, json) : NULL;
}

JNIEXPORT jbyteArray JNICALL JNI(feed)(JNIEnv *env, jclass cls, jlong id, jfloatArray pcm) {
    jsize count = (*env)->GetArrayLength(env, pcm);
    jfloat *samples = (*env)->GetFloatArrayElements(env, pcm, NULL);
    if (!samples) return NULL;
    char *json = vis_transcribe_live_feed((VisTranscriber *)(intptr_t)id, samples, (size_t)count);
    (*env)->ReleaseFloatArrayElements(env, pcm, samples, JNI_ABORT);
    return result(env, json);
}

JNIEXPORT jbyteArray JNICALL JNI(finish)(JNIEnv *env, jclass cls, jlong id) {
    return result(env, vis_transcribe_live_finish((VisTranscriber *)(intptr_t)id));
}

JNIEXPORT void JNICALL JNI(drop)(JNIEnv *env, jclass cls, jlong id) {
    vis_transcribe_live_cancel((VisTranscriber *)(intptr_t)id);
}

JNIEXPORT void JNICALL JNI(interrupt)(JNIEnv *env, jclass cls, jlong id) {
    vis_transcribe_cancel((VisTranscriber *)(intptr_t)id);
}

JNIEXPORT void JNICALL JNI(release)(JNIEnv *env, jclass cls, jlong id) {
    vis_transcribe_close((VisTranscriber *)(intptr_t)id);
}
