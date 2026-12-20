set(ANDROID_ABI "$ENV{VIS_ANDROID_ABI}")
set(ANDROID_PLATFORM android-24)
include("$ENV{ANDROID_NDK_HOME}/build/cmake/android.toolchain.cmake")
