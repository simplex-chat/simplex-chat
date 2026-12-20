package chat.simplex.common.platform

import com.sun.jna.NativeLibrary
import com.sun.jna.Platform
import java.io.File
import java.io.IOException

private const val FONTCONFIG_FILE = "FONTCONFIG_FILE"
private const val REJECT_WEB_FONTS_FILE = "fontconfig.conf"
private const val REJECT_WEB_FONTS_CONFIG = """<fontconfig>
  <include>fonts.conf</include>
  <selectfont>
    <rejectfont>
      <glob>/*.woff</glob>
      <glob>/*.woff2</glob>
      <glob>/*.WOFF</glob>
      <glob>/*.WOFF2</glob>
    </rejectfont>
  </selectfont>
</fontconfig>
"""

fun rejectWebFonts(dir: File) {
  val config = File(dir, REJECT_WEB_FONTS_FILE)
  try {
    if (!config.isFile || config.readText() != REJECT_WEB_FONTS_CONFIG) config.writeText(REJECT_WEB_FONTS_CONFIG)
  } catch (e: IOException) {
    Log.w(TAG, "fontconfig: cannot write ${config.path}: ${e.message}")
    return
  }
  NativeLibrary.getInstance(Platform.C_LIBRARY_NAME).getFunction("setenv").invokeInt(arrayOf<Any>(FONTCONFIG_FILE, config.absolutePath, 0))
}
