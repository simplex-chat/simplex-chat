package chat.simplex.common.views.helpers

import android.content.pm.PackageManager
import android.content.pm.Signature
import android.os.Build
import android.os.Process
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.platform.*

internal val appSource: AppSource? by lazy {
  try {
    signingCertificate()?.let { AppSource.signedWith(certificateFingerprint(it.toByteArray())) }
  } catch (e: Exception) {
    Log.e(TAG, "Signing certificate not read: ${e.stackTraceToString()}")
    null
  }
}

actual fun setupUpdateChecker() = withLongRunningApi {
  updateCheckerJob.cancel()
  if (appPrefs.appUpdateChannel.get() == AppUpdatesChannel.DISABLED) {
    return@withLongRunningApi
  }
  checkForUpdate()
  createUpdateJob()
}

actual fun checkForUpdate() {
  appSource?.let { checkForSourceUpdate(it, apkAssetName(Process.is64Bit())) }
}

private fun signingCertificate(): Signature? {
  val packageManager = androidAppContext.packageManager
  val packageName = androidAppContext.packageName
  return if (Build.VERSION.SDK_INT >= Build.VERSION_CODES.P) {
    packageManager.getPackageInfo(packageName, PackageManager.GET_SIGNING_CERTIFICATES).signingInfo?.apkContentsSigners?.firstOrNull()
  } else {
    @Suppress("DEPRECATION")
    packageManager.getPackageInfo(packageName, PackageManager.GET_SIGNATURES).signatures?.firstOrNull()
  }
}
