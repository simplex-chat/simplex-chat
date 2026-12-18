package chat.simplex.common.platform

import androidx.compose.ui.platform.ClipboardManager
import androidx.compose.ui.platform.UriHandler
import androidx.compose.ui.text.AnnotatedString
import chat.simplex.common.model.*
import chat.simplex.common.views.helpers.*
import java.io.File
import java.net.URI
import java.net.URLEncoder
import chat.simplex.res.*
import java.awt.Desktop
import java.awt.Toolkit
import java.awt.datatransfer.DataFlavor
import java.awt.datatransfer.StringSelection
import java.awt.datatransfer.UnsupportedFlavorException

actual fun UriHandler.sendEmail(subject: String, body: CharSequence) {
  val subjectEncoded = URLEncoder.encode(subject, "UTF-8").replace("+", "%20")
  val bodyEncoded = URLEncoder.encode(subject, "UTF-8").replace("+", "%20")
  openUri("mailto:?subject=$subjectEncoded&body=$bodyEncoded")
}

actual fun ClipboardManager.shareText(text: String) {
  setText(AnnotatedString(text))
  showToast(MR.strings.copied.localized())
}

actual fun ClipboardManager.copyPrivateText(text: String) {
  setText(AnnotatedString(text))
}

actual fun copyToPrimarySelection(text: String) {
  try {
    Toolkit.getDefaultToolkit().systemSelection?.setContents(StringSelection(text), null)
  } catch (e: Exception) {
    Log.e(TAG, "Unable to set the primary selection: ${e.stackTraceToString()}")
  }
}

fun primarySelectionText(): String? =
  try {
    Toolkit.getDefaultToolkit().systemSelection?.getData(DataFlavor.stringFlavor) as? String
  } catch (e: UnsupportedFlavorException) {
    null
  } catch (e: Exception) {
    Log.e(TAG, "Unable to read the primary selection: ${e.stackTraceToString()}")
    null
  }

actual fun shareFile(text: String, fileSource: CryptoFile) {
  withLongRunningApi {
    FileChooserLauncher(false) { to: URI? ->
      if (to != null) {
        val absolutePath = if (fileSource.isAbsolutePath) fileSource.filePath else getAppFilePath(fileSource.filePath)
        if (fileSource.cryptoArgs != null) {
          try {
            decryptCryptoFile(absolutePath, fileSource.cryptoArgs, to.toFile().absolutePath)
            showToast(generalGetString(MR.strings.file_saved))
          } catch (e: Exception) {
            Log.e(TAG, "Unable to decrypt crypto file: " + e.stackTraceToString())
            AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.error), text = e.stackTraceToString())
          }
        } else {
          copyFileToFile(File(absolutePath), to) {}
        }
      }
    }.launch(fileSource.filePath)
  }
}

actual fun openFile(fileSource: CryptoFile) {
  try {
    val filePath = filePathForShare(fileSource) ?: return
    Desktop.getDesktop().open(File(filePath))
  } catch (e: Exception) {
    Log.e(TAG, "Unable to open the file: " + e.stackTraceToString())
    AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.error), text = e.stackTraceToString())
  }
}

fun filePathForShare(fileSource: CryptoFile): String? {
  return if (fileSource.cryptoArgs != null) {
    val tmpFile = File(tmpDir, fileSource.filePath)
    tmpFile.deleteOnExit()
    try {
      decryptCryptoFile(getAppFilePath(fileSource.filePath), fileSource.cryptoArgs ?: return null, tmpFile.absolutePath)
    } catch (e: Exception) {
      Log.e(TAG, "Unable to decrypt crypto file: " + e.stackTraceToString())
      AlertManager.shared.showAlertMsg(title = generalGetString(MR.strings.error), text = e.stackTraceToString())
      return null
    }
    tmpFile.absolutePath
  } else {
    getAppFilePath(fileSource.filePath)
  }
}
