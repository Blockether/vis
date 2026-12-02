package com.blockether.viscompanion;

import android.app.Notification;
import android.app.NotificationChannel;
import android.app.NotificationManager;
import android.app.PendingIntent;
import android.app.Service;
import android.content.Context;
import android.content.Intent;
import android.content.pm.ServiceInfo;
import android.os.Build;
import android.os.IBinder;

/**
 * Keeps Vis out of the cached-app freezer while the browser shows a sign-in page.
 * Android 14 and later freeze a background app. A frozen app does not accept the
 * loopback return, so the browser waited until the person opened Vis again.
 * A short service needs no permission and ends after about three minutes. After
 * that, the sign-in still ends when the person opens Vis.
 */
public class OAuthReturnService extends Service {
    private static final String CHANNEL = "sign-in";
    private static final int ID = 7711;

    /** Call while Vis is in the foreground: Android refuses a later start. */
    static void start(Context context) {
        // Android 13 and earlier do not freeze cached apps by default.
        if (Build.VERSION.SDK_INT < 34) return;
        try {
            context.startForegroundService(new Intent(context, OAuthReturnService.class));
        } catch (RuntimeException refused) {
            /* Without the service, the return arrives when the person opens Vis. */
        }
    }

    static void stop(Context context) {
        if (Build.VERSION.SDK_INT < 34) return;
        context.stopService(new Intent(context, OAuthReturnService.class));
    }

    @Override public int onStartCommand(Intent intent, int flags, int startId) {
        getSystemService(NotificationManager.class).createNotificationChannel(
                new NotificationChannel(CHANNEL, "Sign-in", NotificationManager.IMPORTANCE_LOW));
        Notification.Builder notice = new Notification.Builder(this, CHANNEL)
                .setSmallIcon(getApplicationInfo().icon)
                .setContentTitle("Waiting for your sign-in")
                .setContentText("Finish the sign-in in the browser.")
                .setOnlyAlertOnce(true)
                .setOngoing(true);
        Intent open = getPackageManager().getLaunchIntentForPackage(getPackageName());
        if (open != null)
            notice.setContentIntent(PendingIntent.getActivity(this, 0, open, PendingIntent.FLAG_IMMUTABLE));
        try {
            startForeground(ID, notice.build(), ServiceInfo.FOREGROUND_SERVICE_TYPE_SHORT_SERVICE);
        } catch (RuntimeException refused) {
            stopSelf();
        }
        return START_NOT_STICKY;
    }

    /** The short-service limit. Stop now, or Android reports the app as not responding. */
    @Override public void onTimeout(int startId) { stopSelf(); }

    @Override public void onTaskRemoved(Intent root) { stopSelf(); }

    @Override public IBinder onBind(Intent intent) { return null; }
}
