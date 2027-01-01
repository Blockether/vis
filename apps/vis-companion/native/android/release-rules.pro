# R8 rules for the release app. Capacitor, Firebase, CameraX and AndroidX bring their own.

# Most names stay as in the source. R8 still merges classes and moves code, so a line of
# `adb logcat` can name another class. To read it, run `retrace` with the file
# BUNDLE-METADATA/com.android.tools.build.obfuscation/proguard.map of the .aab. Play has that map.
-dontobfuscate

# scripts/android-unused-libraries.mjs leaves ML Kit out. The barcode scanner still names it.
-dontwarn com.google.mlkit.**
