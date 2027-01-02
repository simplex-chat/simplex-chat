package chat.simplex.app

import chat.simplex.common.platform.androidAppContext
import com.google.android.gms.tasks.Tasks
import com.google.android.play.core.appupdate.AppUpdateManagerFactory
import com.google.android.play.core.install.model.UpdateAvailability
import java.util.concurrent.TimeUnit

fun playUpdateVersionCode(): Int? {
  val info = Tasks.await(AppUpdateManagerFactory.create(androidAppContext).appUpdateInfo, 30, TimeUnit.SECONDS)
  return if (info.updateAvailability() == UpdateAvailability.UPDATE_AVAILABLE) info.availableVersionCode() else null
}
