package chat.simplex.common.ui.theme

import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Modifier
import androidx.compose.ui.draw.drawBehind
import androidx.compose.ui.geometry.Offset
import androidx.compose.ui.graphics.*
import androidx.compose.ui.graphics.layer.GraphicsLayer
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.unit.*
import chat.simplex.common.model.ChatController
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatLayoutMode
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.ThemeManager.colorFromReadableHex
import chat.simplex.common.ui.theme.ThemeManager.toReadableHex
import chat.simplex.common.views.helpers.*
import kotlinx.coroutines.flow.MutableStateFlow
import kotlinx.serialization.SerialName
import kotlinx.serialization.Serializable
import chat.simplex.res.*
import kotlinx.serialization.Transient
import java.util.UUID

// Spec: spec/services/theme.md#DefaultTheme
enum class DefaultTheme {
  LIGHT, DARK, SIMPLEX, BLACK;

  companion object {
    const val SYSTEM_THEME_NAME: String = "SYSTEM"
  }

  val themeName: String
    get() = name

  val mode: DefaultThemeMode get() = if (this == LIGHT) DefaultThemeMode.LIGHT else DefaultThemeMode.DARK

  fun hasChangedAnyColor(overrides: ThemeOverrides?): Boolean {
    if (overrides == null) return false
    return overrides.colors != ThemeColors() ||
        overrides.wallpaper != null && (overrides.wallpaper.background != null || overrides.wallpaper.tint != null)
  }
}

@Serializable
enum class DefaultThemeMode {
  @SerialName("light") LIGHT,
  @SerialName("dark") DARK
}

// Spec: spec/services/theme.md#AppColors
@Stable
class AppColors(
  title: Color,
  primaryVariant2: Color,
  sentMessage: Color,
  sentQuote: Color,
  receivedMessage: Color,
  receivedQuote: Color,
) {
  var title by mutableStateOf(title, structuralEqualityPolicy())
    internal set
  var primaryVariant2 by mutableStateOf(primaryVariant2, structuralEqualityPolicy())
    internal set
  var sentMessage by mutableStateOf(sentMessage, structuralEqualityPolicy())
    internal set
  var sentQuote by mutableStateOf(sentQuote, structuralEqualityPolicy())
    internal set
  var receivedMessage by mutableStateOf(receivedMessage, structuralEqualityPolicy())
    internal set
  var receivedQuote by mutableStateOf(receivedQuote, structuralEqualityPolicy())
    internal set

  fun copy(
    title: Color = this.title,
    primaryVariant2: Color = this.primaryVariant2,
    sentMessage: Color = this.sentMessage,
    sentQuote: Color = this.sentQuote,
    receivedMessage: Color = this.receivedMessage,
    receivedQuote: Color = this.receivedQuote,
  ): AppColors = AppColors(
    title,
    primaryVariant2,
    sentMessage,
    sentQuote,
    receivedMessage,
    receivedQuote,
  )

  override fun toString(): String {
    return buildString {
      append("AppColors(")
      append("title=$title, ")
      append("primaryVariant2=$primaryVariant2, ")
      append("sentMessage=$sentMessage, ")
      append("sentQuote=$sentQuote, ")
      append("receivedMessage=$receivedMessage, ")
      append("receivedQuote=$receivedQuote")
      append(")")
    }
  }
}

// Spec: spec/services/theme.md#AppWallpaper
@Stable
class AppWallpaper(
  background: Color? = null,
  tint: Color? = null,
  type: WallpaperType = WallpaperType.Empty,
) {
  var background by mutableStateOf(background, structuralEqualityPolicy())
    internal set
  var tint by mutableStateOf(tint, structuralEqualityPolicy())
    internal set
  var type by mutableStateOf(type, structuralEqualityPolicy())
    internal set

  fun copy(
    background: Color? = this.background,
    tint: Color? = this.tint,
    type: WallpaperType = this.type,
  ): AppWallpaper = AppWallpaper(
    background,
    tint,
    type,
  )

  override fun toString(): String {
    return buildString {
      append("AppWallpaper(")
      append("background=$background, ")
      append("tint=$tint, ")
      append("type=$type")
      append(")")
    }
  }
}

// Spec: spec/services/theme.md#ThemeColor
enum class ThemeColor {
  PRIMARY, PRIMARY_VARIANT, SECONDARY, SECONDARY_VARIANT, BACKGROUND, SURFACE, TITLE, SENT_MESSAGE, SENT_QUOTE, RECEIVED_MESSAGE, RECEIVED_QUOTE, PRIMARY_VARIANT2, WALLPAPER_BACKGROUND, WALLPAPER_TINT;

  fun fromColors(colors: Colors, appColors: AppColors, appWallpaper: AppWallpaper): Color? {
    return when (this) {
      PRIMARY -> colors.primary
      PRIMARY_VARIANT -> colors.primaryVariant
      SECONDARY -> colors.secondary
      SECONDARY_VARIANT -> colors.secondaryVariant
      BACKGROUND -> colors.background
      SURFACE -> colors.surface
      TITLE -> appColors.title
      PRIMARY_VARIANT2 -> appColors.primaryVariant2
      SENT_MESSAGE -> appColors.sentMessage
      SENT_QUOTE -> appColors.sentQuote
      RECEIVED_MESSAGE -> appColors.receivedMessage
      RECEIVED_QUOTE -> appColors.receivedQuote
      WALLPAPER_BACKGROUND -> appWallpaper.background
      WALLPAPER_TINT -> appWallpaper.tint
    }
  }

  val text: String
    get() = when (this) {
      PRIMARY -> generalGetString(MR.strings.color_primary)
      PRIMARY_VARIANT -> generalGetString(MR.strings.color_primary_variant)
      SECONDARY -> generalGetString(MR.strings.color_secondary)
      SECONDARY_VARIANT -> generalGetString(MR.strings.color_secondary_variant)
      BACKGROUND -> generalGetString(MR.strings.color_background)
      SURFACE -> generalGetString(MR.strings.color_surface)
      TITLE -> generalGetString(MR.strings.color_title)
      PRIMARY_VARIANT2 -> generalGetString(MR.strings.color_primary_variant2)
      SENT_MESSAGE -> generalGetString(MR.strings.color_sent_message)
      SENT_QUOTE -> generalGetString(MR.strings.color_sent_quote)
      RECEIVED_MESSAGE -> generalGetString(MR.strings.color_received_message)
      RECEIVED_QUOTE -> generalGetString(MR.strings.color_received_quote)
      WALLPAPER_BACKGROUND -> generalGetString(MR.strings.color_wallpaper_background)
      WALLPAPER_TINT -> generalGetString(MR.strings.color_wallpaper_tint)
    }
}

// Spec: spec/services/theme.md#ThemeColors
@Serializable
data class ThemeColors(
  @SerialName("accent")
  val primary: String? = null,
  @SerialName("accentVariant")
  val primaryVariant: String? = null,
  val secondary: String? = null,
  val secondaryVariant: String? = null,
  val background: String? = null,
  @SerialName("menus")
  val surface: String? = null,
  val title: String? = null,
  @SerialName("accentVariant2")
  val primaryVariant2: String? = null,
  val sentMessage: String? = null,
  @SerialName("sentReply")
  val sentQuote: String? = null,
  val receivedMessage: String? = null,
  @SerialName("receivedReply")
  val receivedQuote: String? = null,
) {
  companion object {
    fun from(colors: Colors, appColors: AppColors): ThemeColors =
      ThemeColors(
        primary = colors.primary.toReadableHex(),
        primaryVariant = colors.primaryVariant.toReadableHex(),
        secondary = colors.secondary.toReadableHex(),
        secondaryVariant = colors.secondaryVariant.toReadableHex(),
        background = colors.background.toReadableHex(),
        surface = colors.surface.toReadableHex(),
        title = appColors.title.toReadableHex(),
        primaryVariant2 = appColors.primaryVariant2.toReadableHex(),
        sentMessage = appColors.sentMessage.toReadableHex(),
        sentQuote = appColors.sentQuote.toReadableHex(),
        receivedMessage = appColors.receivedMessage.toReadableHex(),
        receivedQuote = appColors.receivedQuote.toReadableHex(),
      )
  }
}

// Spec: spec/services/theme.md#ThemeWallpaper
@Serializable
data class ThemeWallpaper (
  val preset: String? = null,
  val scale: Float? = null,
  val scaleType: WallpaperScaleType? = null,
  val background: String? = null,
  val tint: String? = null,
  val image: String? = null,
  val imageFile: String? = null,
) {
  fun toAppWallpaper(): AppWallpaper {
    return AppWallpaper(
      background = background?.colorFromReadableHex(),
      tint = tint?.colorFromReadableHex(),
      type = WallpaperType.from(this) ?: WallpaperType.Empty
    )
  }

  fun withFilledWallpaperBase64(): ThemeWallpaper {
    val aw = toAppWallpaper()
    val type = aw.type
    return ThemeWallpaper(
      image = if (type is WallpaperType.Image && type.image != null) resizeImageToStrSize(type.image!!, 5_000_000) else null,
      imageFile = null,
      preset = if (type is WallpaperType.Preset) type.filename else null,
      scale = if (type is WallpaperType.Preset) type.scale else if (type is WallpaperType.Image) type.scale else 1f,
      scaleType = if (type is WallpaperType.Image) type.scaleType else null,
      background = aw.background?.toReadableHex(),
      tint = aw.tint?.toReadableHex(),
    )
  }

  fun withFilledWallpaperPath(): ThemeWallpaper {
    val aw = toAppWallpaper()
    val type = aw.type
    return ThemeWallpaper(
      image = null,
      imageFile = if (type is WallpaperType.Image) type.filename else null,
      preset = if (type is WallpaperType.Preset) type.filename else null,
      scale = if (scale == null) null else if (type is WallpaperType.Preset) type.scale else if (type is WallpaperType.Image) scale else null,
      scaleType = if (scaleType == null) null else if (type is WallpaperType.Image) type.scaleType else null,
      background = aw.background?.toReadableHex(),
      tint = aw.tint?.toReadableHex(),
    )
  }

 fun importFromString(): ThemeWallpaper =
   if (preset == null && image != null) {
     // Need to save image from string and to save its path
     try {
       val parsed = base64ToBitmap(image)
       val filename = saveWallpaperFile(parsed)
       copy(image = null, imageFile = filename)
     } catch (e: Exception) {
       Log.e(TAG, "Error while parsing/copying the image: ${e.stackTraceToString()}")
       ThemeWallpaper()
     }
   } else this

  companion object {
    fun from(type: WallpaperType, background: String?, tint: String?): ThemeWallpaper {
      return ThemeWallpaper(
        image = null,
        imageFile = if (type is WallpaperType.Image) type.filename else null,
        preset = if (type is WallpaperType.Preset) type.filename else null,
        scale = if (type is WallpaperType.Preset) type.scale else if (type is WallpaperType.Image) type.scale else null,
        scaleType = if (type is WallpaperType.Image) type.scaleType else null,
        background = background,
        tint = tint,
      )
    }
  }
}

@Serializable
data class ThemesFile(
  val themes: List<ThemeOverrides> = emptyList()
)

// Spec: spec/services/theme.md#ThemeOverrides
@Serializable
data class ThemeOverrides (
  val themeId: String = UUID.randomUUID().toString(),
  val base: DefaultTheme,
  val colors: ThemeColors = ThemeColors(),
  val wallpaper: ThemeWallpaper? = null,
) {

  fun isSame(type: WallpaperType?, themeName: String): Boolean =
    (
        (wallpaper?.preset != null && type is WallpaperType.Preset && wallpaper.preset == type.filename) ||
        (wallpaper?.imageFile != null && type is WallpaperType.Image) ||
        (wallpaper?.preset == null && wallpaper?.imageFile == null && (type == WallpaperType.Empty || type == null))
    ) && base.themeName == themeName

  fun withUpdatedColor(name: ThemeColor, color: String?): ThemeOverrides {
    return copy(
      colors = when (name) {
        ThemeColor.PRIMARY -> colors.copy(primary = color)
        ThemeColor.PRIMARY_VARIANT -> colors.copy(primaryVariant = color)
        ThemeColor.SECONDARY -> colors.copy(secondary = color)
        ThemeColor.SECONDARY_VARIANT -> colors.copy(secondaryVariant = color)
        ThemeColor.BACKGROUND -> colors.copy(background = color)
        ThemeColor.SURFACE -> colors.copy(surface = color)
        ThemeColor.TITLE -> colors.copy(title = color)
        ThemeColor.PRIMARY_VARIANT2 -> colors.copy(primaryVariant2 = color)
        ThemeColor.SENT_MESSAGE -> colors.copy(sentMessage = color)
        ThemeColor.SENT_QUOTE -> colors.copy(sentQuote = color)
        ThemeColor.RECEIVED_MESSAGE -> colors.copy(receivedMessage = color)
        ThemeColor.RECEIVED_QUOTE -> colors.copy(receivedQuote = color)
        ThemeColor.WALLPAPER_BACKGROUND -> colors.copy()
        ThemeColor.WALLPAPER_TINT -> colors.copy()
      }, wallpaper = when (name) {
        ThemeColor.WALLPAPER_BACKGROUND -> wallpaper?.copy(background = color)
        ThemeColor.WALLPAPER_TINT -> wallpaper?.copy(tint = color)
        else -> wallpaper?.copy()
      }
    )
  }

  fun toColors(base: DefaultTheme, perChatTheme: ThemeColors?, perUserTheme: ThemeColors?, presetWallpaperTheme: ThemeColors?, baseColorsOverride: Colors? = null): Colors {
    val baseColors = baseColorsOverride ?: when (base) {
      DefaultTheme.LIGHT -> LightColorPalette
      DefaultTheme.DARK -> DarkColorPalette
      DefaultTheme.SIMPLEX -> SimplexColorPalette
      DefaultTheme.BLACK -> BlackColorPalette
    }
    return baseColors.copy(
      primary = perChatTheme?.primary?.colorFromReadableHex() ?: perUserTheme?.primary?.colorFromReadableHex() ?: colors.primary?.colorFromReadableHex() ?: presetWallpaperTheme?.primary?.colorFromReadableHex() ?: baseColors.primary,
      primaryVariant = perChatTheme?.primaryVariant?.colorFromReadableHex() ?: perUserTheme?.primaryVariant?.colorFromReadableHex() ?: colors.primaryVariant?.colorFromReadableHex() ?: presetWallpaperTheme?.primaryVariant?.colorFromReadableHex() ?: baseColors.primaryVariant,
      secondary = perChatTheme?.secondary?.colorFromReadableHex() ?: perUserTheme?.secondary?.colorFromReadableHex() ?: colors.secondary?.colorFromReadableHex() ?: presetWallpaperTheme?.secondary?.colorFromReadableHex() ?: baseColors.secondary,
      secondaryVariant = perChatTheme?.secondaryVariant?.colorFromReadableHex() ?: perUserTheme?.secondaryVariant?.colorFromReadableHex() ?: colors.secondaryVariant?.colorFromReadableHex() ?: presetWallpaperTheme?.secondaryVariant?.colorFromReadableHex() ?: baseColors.secondaryVariant,
      background = perChatTheme?.background?.colorFromReadableHex() ?: perUserTheme?.background?.colorFromReadableHex() ?: colors.background?.colorFromReadableHex() ?: presetWallpaperTheme?.background?.colorFromReadableHex() ?: baseColors.background,
      surface = perChatTheme?.surface?.colorFromReadableHex() ?: perUserTheme?.surface?.colorFromReadableHex() ?: colors.surface?.colorFromReadableHex() ?: presetWallpaperTheme?.surface?.colorFromReadableHex() ?: baseColors.surface,
    )
  }

  fun toAppColors(base: DefaultTheme, perChatTheme: ThemeColors?, perChatWallpaperType: WallpaperType?, perUserTheme: ThemeColors?, perUserWallpaperType: WallpaperType?, presetWallpaperTheme: ThemeColors?, baseAppColorsOverride: AppColors? = null): AppColors {
    val baseColors = baseAppColorsOverride ?: when (base) {
      DefaultTheme.LIGHT -> LightColorPaletteApp
      DefaultTheme.DARK -> DarkColorPaletteApp
      DefaultTheme.SIMPLEX -> SimplexColorPaletteApp
      DefaultTheme.BLACK -> BlackColorPaletteApp
    }

    val sentMessageFallback = colors.sentMessage?.colorFromReadableHex() ?: presetWallpaperTheme?.sentMessage?.colorFromReadableHex() ?: baseColors.sentMessage
    val sentQuoteFallback = colors.sentQuote?.colorFromReadableHex() ?: presetWallpaperTheme?.sentQuote?.colorFromReadableHex() ?: baseColors.sentQuote
    val receivedMessageFallback = colors.receivedMessage?.colorFromReadableHex() ?: presetWallpaperTheme?.receivedMessage?.colorFromReadableHex() ?: baseColors.receivedMessage
    val receivedQuoteFallback = colors.receivedQuote?.colorFromReadableHex() ?: presetWallpaperTheme?.receivedQuote?.colorFromReadableHex() ?: baseColors.receivedQuote
    return baseColors.copy(
      title = perChatTheme?.title?.colorFromReadableHex() ?: perUserTheme?.title?.colorFromReadableHex() ?: colors.title?.colorFromReadableHex() ?: presetWallpaperTheme?.title?.colorFromReadableHex() ?: baseColors.title,
      primaryVariant2 = perChatTheme?.primaryVariant2?.colorFromReadableHex() ?: perUserTheme?.primaryVariant2?.colorFromReadableHex() ?: colors.primaryVariant2?.colorFromReadableHex() ?: presetWallpaperTheme?.primaryVariant2?.colorFromReadableHex() ?: baseColors.primaryVariant2,
      sentMessage = if (perChatTheme?.sentMessage != null) perChatTheme.sentMessage.colorFromReadableHex()
        else if (perUserTheme != null && (perChatWallpaperType == null || perUserWallpaperType == null || perChatWallpaperType.sameType(perUserWallpaperType))) perUserTheme.sentMessage?.colorFromReadableHex() ?: sentMessageFallback
        else sentMessageFallback,
      sentQuote = if (perChatTheme?.sentQuote != null) perChatTheme.sentQuote.colorFromReadableHex()
        else if (perUserTheme != null && (perChatWallpaperType == null || perUserWallpaperType == null || perChatWallpaperType.sameType(perUserWallpaperType))) perUserTheme.sentQuote?.colorFromReadableHex() ?: sentQuoteFallback
        else sentQuoteFallback,
      receivedMessage = if (perChatTheme?.receivedMessage != null) perChatTheme.receivedMessage.colorFromReadableHex()
        else if (perUserTheme != null && (perChatWallpaperType == null || perUserWallpaperType == null || perChatWallpaperType.sameType(perUserWallpaperType))) perUserTheme.receivedMessage?.colorFromReadableHex() ?: receivedMessageFallback
        else receivedMessageFallback,
      receivedQuote = if (perChatTheme?.receivedQuote != null) perChatTheme.receivedQuote.colorFromReadableHex()
        else if (perUserTheme != null && (perChatWallpaperType == null || perUserWallpaperType == null || perChatWallpaperType.sameType(perUserWallpaperType))) perUserTheme.receivedQuote?.colorFromReadableHex() ?: receivedQuoteFallback
        else receivedQuoteFallback,
    )
  }

  fun toAppWallpaper(themeOverridesForType: WallpaperType?, perChatTheme: ThemeModeOverride?, perUserTheme: ThemeModeOverride?, materialBackgroundColor: Color): AppWallpaper {
    val mainType = when {
      themeOverridesForType != null -> themeOverridesForType
      // type can be null if override is empty `"wallpaper": "{}"`, in this case no wallpaper is needed, empty.
      // It's not null to override upper level wallpaper
      perChatTheme?.wallpaper != null -> perChatTheme.wallpaper.toAppWallpaper().type
      perUserTheme?.wallpaper != null -> perUserTheme.wallpaper.toAppWallpaper().type
      else -> wallpaper?.toAppWallpaper()?.type ?: return AppWallpaper()
    }
    val first: ThemeWallpaper? = if (mainType.sameType(perChatTheme?.wallpaper?.toAppWallpaper()?.type)) perChatTheme?.wallpaper else null
    val second: ThemeWallpaper? = if (mainType.sameType(perUserTheme?.wallpaper?.toAppWallpaper()?.type)) perUserTheme?.wallpaper else null
    val third: ThemeWallpaper? = if (mainType.sameType(this.wallpaper?.toAppWallpaper()?.type)) this.wallpaper else null

    return AppWallpaper(type = when (mainType) {
        is WallpaperType.Preset -> mainType.copy(
          scale = mainType.scale ?: first?.scale ?: second?.scale ?: third?.scale
        )
        is WallpaperType.Image -> mainType.copy(
          scale = if (themeOverridesForType == null) mainType.scale ?: first?.scale ?: second?.scale ?: third?.scale else second?.scale ?: third?.scale ?: mainType.scale,
          scaleType = if (themeOverridesForType == null) mainType.scaleType ?: first?.scaleType ?: second?.scaleType ?: third?.scaleType else second?.scaleType ?: third?.scaleType ?: mainType.scaleType,
          filename = if (themeOverridesForType == null) mainType.filename else first?.imageFile ?: second?.imageFile ?: third?.imageFile ?: mainType.filename,
        )
        is WallpaperType.Empty -> mainType
      },
      background = (first?.background ?: second?.background ?: third?.background)?.colorFromReadableHex() ?: mainType.defaultBackgroundColor(base, materialBackgroundColor),
      tint = (first?.tint ?: second?.tint ?: third?.tint)?.colorFromReadableHex() ?: mainType.defaultTintColor(base)
    )
  }

  fun withFilledColors(base: DefaultTheme, perChatTheme: ThemeColors?, perChatWallpaperType: WallpaperType?, perUserTheme: ThemeColors?, perUserWallpaperType: WallpaperType?, presetWallpaperTheme: ThemeColors?): ThemeColors {
    val c = toColors(base, perChatTheme, perUserTheme, presetWallpaperTheme)
    val ac = toAppColors(base, perChatTheme, perChatWallpaperType, perUserTheme, perUserWallpaperType, presetWallpaperTheme)
    return ThemeColors(
      primary = c.primary.toReadableHex(),
      primaryVariant = c.primaryVariant.toReadableHex(),
      secondary = c.secondary.toReadableHex(),
      secondaryVariant = c.secondaryVariant.toReadableHex(),
      background = c.background.toReadableHex(),
      surface = c.surface.toReadableHex(),
      title = ac.title.toReadableHex(),
      primaryVariant2 = ac.primaryVariant2.toReadableHex(),
      sentMessage = ac.sentMessage.toReadableHex(),
      sentQuote = ac.sentQuote.toReadableHex(),
      receivedMessage = ac.receivedMessage.toReadableHex(),
      receivedQuote = ac.receivedQuote.toReadableHex(),
    )
  }
}

fun List<ThemeOverrides>.getTheme(themeId: String?): ThemeOverrides? =
  firstOrNull { it.themeId == themeId }

fun List<ThemeOverrides>.getTheme(themeId: String?, type: WallpaperType?, base: DefaultTheme): ThemeOverrides? =
  firstOrNull { it.themeId == themeId || it.isSame(type, base.themeName)}

fun List<ThemeOverrides>.replace(theme: ThemeOverrides): List<ThemeOverrides> {
  val index = indexOfFirst { it.themeId == theme.themeId ||
      // prevent situation when two themes has the same type but different theme id (maybe something was changed in prefs by hand)
      it.isSame(WallpaperType.from(theme.wallpaper), theme.base.themeName)
  }
  return if (index != -1) {
    val a = ArrayList(this)
    a[index] = theme
    a
  } else {
    this + theme
  }
}

fun List<ThemeOverrides>.sameTheme(type: WallpaperType?, themeName: String): ThemeOverrides? = firstOrNull { it.isSame(type, themeName) }

/** See [ThemesTest.testSkipDuplicates] */
fun List<ThemeOverrides>.skipDuplicates(): List<ThemeOverrides> {
  val res = ArrayList<ThemeOverrides>()
  forEach { theme ->
    val themeType = WallpaperType.from(theme.wallpaper)
    if (res.none { it.themeId == theme.themeId || it.isSame(themeType, theme.base.themeName) }) {
      res.add(theme)
    }
  }
  return res
}

// Spec: spec/services/theme.md#ThemeModeOverrides
@Serializable
data class ThemeModeOverrides (
  val light: ThemeModeOverride? = null,
  val dark: ThemeModeOverride? = null,
  val chatLayout: ChatLayoutMode? = null
) {
  fun preferredMode(darkTheme: Boolean): ThemeModeOverride? = when (darkTheme) {
    false -> light
    else -> dark
  }

  fun layoutOnly(): ThemeModeOverrides? = chatLayout?.let { ThemeModeOverrides(chatLayout = it) }
}

fun ThemeModeOverrides?.withChatLayout(chatLayout: ChatLayoutMode?): ThemeModeOverrides? =
  (this ?: ThemeModeOverrides()).copy(chatLayout = chatLayout).takeIf { it != ThemeModeOverrides() }

// Spec: spec/services/theme.md#ThemeModeOverride
@Serializable
data class ThemeModeOverride (
  val mode: DefaultThemeMode = CurrentColors.value.base.mode,
  val colors: ThemeColors = ThemeColors(),
  val wallpaper: ThemeWallpaper? = null,
) {

  @Transient
  val type = WallpaperType.from(wallpaper)

  fun withUpdatedColor(name: ThemeColor, color: String?): ThemeModeOverride {
    return copy(colors = when (name) {
      ThemeColor.PRIMARY -> colors.copy(primary = color)
      ThemeColor.PRIMARY_VARIANT -> colors.copy(primaryVariant = color)
      ThemeColor.SECONDARY -> colors.copy(secondary = color)
      ThemeColor.SECONDARY_VARIANT -> colors.copy(secondaryVariant = color)
      ThemeColor.BACKGROUND -> colors.copy(background = color)
      ThemeColor.SURFACE -> colors.copy(surface = color)
      ThemeColor.TITLE -> colors.copy(title = color)
      ThemeColor.PRIMARY_VARIANT2 -> colors.copy(primaryVariant2 = color)
      ThemeColor.SENT_MESSAGE -> colors.copy(sentMessage = color)
      ThemeColor.SENT_QUOTE -> colors.copy(sentQuote = color)
      ThemeColor.RECEIVED_MESSAGE -> colors.copy(receivedMessage = color)
      ThemeColor.RECEIVED_QUOTE -> colors.copy(receivedQuote = color)
      ThemeColor.WALLPAPER_BACKGROUND -> colors.copy()
      ThemeColor.WALLPAPER_TINT -> colors.copy()
    }, wallpaper = when (name) {
      ThemeColor.WALLPAPER_BACKGROUND -> wallpaper?.copy(background = color)
      ThemeColor.WALLPAPER_TINT -> wallpaper?.copy(tint = color)
      else -> wallpaper?.copy()
    }
    )
  }

  fun removeSameColors(base: DefaultTheme): ThemeModeOverride {
    val c = when (base) {
      DefaultTheme.LIGHT -> LightColorPalette
      DefaultTheme.DARK -> DarkColorPalette
      DefaultTheme.SIMPLEX -> SimplexColorPalette
      DefaultTheme.BLACK -> BlackColorPalette
    }
    val ac = when (base) {
      DefaultTheme.LIGHT -> LightColorPaletteApp
      DefaultTheme.DARK -> DarkColorPaletteApp
      DefaultTheme.SIMPLEX -> SimplexColorPaletteApp
      DefaultTheme.BLACK -> BlackColorPaletteApp
    }
    val w = when (val wallpaperType = WallpaperType.from(wallpaper)) {
      is WallpaperType.Preset -> {
        val p = PresetWallpaper.from(wallpaperType.filename)
        ThemeWallpaper(
          preset = wallpaperType.filename,
          scale = p?.scale ?: wallpaper?.scale,
          scaleType = null,
          background = p?.background?.get(base)?.toReadableHex(),
          tint = p?.tint?.get(base)?.toReadableHex(),
          image = null,
          imageFile = null,
        )
      }
      is WallpaperType.Image -> {
        ThemeWallpaper(
          preset = null,
          scale = null,
          scaleType = WallpaperScaleType.FILL,
          background = Color.Transparent.toReadableHex(),
          tint = Color.Transparent.toReadableHex(),
          image = null,
          imageFile = null,
        )
      }
      else -> {
        ThemeWallpaper()
      }
    }

    return copy(
      colors = ThemeColors(
        primary = if (colors.primary?.colorFromReadableHex() != c.primary) colors.primary else null,
        primaryVariant = if (colors.primaryVariant?.colorFromReadableHex() != c.primaryVariant) colors.primaryVariant else null,
        secondary = if (colors.secondary?.colorFromReadableHex() != c.secondary) colors.secondary else null,
        secondaryVariant = if (colors.secondaryVariant?.colorFromReadableHex() != c.secondaryVariant) colors.secondaryVariant else null,
        background = if (colors.background?.colorFromReadableHex() != c.background) colors.background else null,
        surface = if (colors.surface?.colorFromReadableHex() != c.surface) colors.surface else null,
        title = if (colors.title?.colorFromReadableHex() != ac.title) colors.title else null,
        primaryVariant2 = if (colors.primaryVariant2?.colorFromReadableHex() != ac.primaryVariant2) colors.primaryVariant2 else null,
        sentMessage = if (colors.sentMessage?.colorFromReadableHex() != ac.sentMessage) colors.sentMessage else null,
        sentQuote = if (colors.sentQuote?.colorFromReadableHex() != ac.sentQuote) colors.sentQuote else null,
        receivedMessage = if (colors.receivedMessage?.colorFromReadableHex() != ac.receivedMessage) colors.receivedMessage else null,
        receivedQuote = if (colors.receivedQuote?.colorFromReadableHex() != ac.receivedQuote) colors.receivedQuote else null,
      ),
      wallpaper = wallpaper?.copy(
        preset = wallpaper.preset,
        scale = if (wallpaper.scale != w.scale) wallpaper.scale else null,
        scaleType = if (wallpaper.scaleType != w.scaleType) wallpaper.scaleType else null,
        background = if (wallpaper.background != w.background) wallpaper.background else null,
        tint = if (wallpaper.tint != w.tint) wallpaper.tint else null,
        image = wallpaper.image,
        imageFile = wallpaper.imageFile,
      )
    )
  }

  companion object {
    fun withFilledAppDefaults(mode: DefaultThemeMode, base: DefaultTheme): ThemeModeOverride =
      ThemeModeOverride(
        mode = mode,
        colors = ThemeOverrides(base = base).withFilledColors(base, null, null, null, null, null),
        wallpaper = ThemeWallpaper(preset = PresetWallpaper.SCHOOL.filename)
      )
  }
}

// Canvas color for settings/info screens (drawn behind cards by themedBackground)
// and for the 2dp item divider inside section cards (matches canvas so dividers
// read as gaps showing the screen behind).
// LIGHT: formula derives off-white from palette bg + onBackground — lifts white
// cards above. DARK/BLACK: palette bg (cards already raised via founder's
// formula in Section.kt). SIMPLEX: gradient bottom stop (darker), since the
// canvas itself is a gradient drawn by themedBackgroundBrush.
fun canvasColorForCurrentTheme(): Color {
  val theme = CurrentColors.value
  val c = theme.colors
  return when (theme.base) {
    DefaultTheme.LIGHT -> c.background
    DefaultTheme.SIMPLEX -> c.background.darker(0.4f)
    else -> c.background
  }
}

// Card background color for SectionView, using Molly's M3 surface container tokens.
fun sectionCardColor(): Color = surfaceContainerLowColor()

private fun tokenColor(light: Color, dark: Color, simplex: Color, black: Color): Color =
  when (CurrentColors.value.base) {
    DefaultTheme.LIGHT -> light
    DefaultTheme.DARK -> dark
    DefaultTheme.SIMPLEX -> simplex
    DefaultTheme.BLACK -> black
  }

fun surfaceContainerLowestColor(): Color =
  CurrentColors.value.dynamic?.containerLowest
    ?: tokenColor(MollySurfaceContainerLowestLight, MollySurfaceContainerLowestDark, Color(0xFF0D1322), Color(0xFF0C0C0D))

fun surfaceContainerLowColor(): Color =
  CurrentColors.value.dynamic?.containerLow
    ?: tokenColor(MollySurfaceContainerLowLight, MollySurfaceContainerLowDark, Color(0xFF182238), Color(0xFF141416))

fun surfaceContainerColor(): Color =
  CurrentColors.value.dynamic?.container
    ?: tokenColor(MollySurfaceContainerLight, MollySurfaceContainerDark, Color(0xFF1C2942), Color(0xFF1B1C1F))

fun surfaceContainerHighColor(): Color =
  CurrentColors.value.dynamic?.containerHigh
    ?: tokenColor(MollySurfaceContainerHighLight, MollySurfaceContainerHighDark, Color(0xFF21304D), Color(0xFF222327))

fun surfaceContainerHighestColor(): Color =
  CurrentColors.value.dynamic?.containerHighest
    ?: tokenColor(MollySurfaceContainerHighestLight, MollySurfaceContainerHighestDark, Color(0xFF283A5C), Color(0xFF28292D))

fun surfaceVariantColor(): Color =
  CurrentColors.value.dynamic?.surfaceVariant
    ?: tokenColor(MollySurfaceVariantLight, MollySurfaceVariantDark, Color(0xFF293449), Color(0xFF2C2D31))

fun onSurfaceVariantColor(): Color =
  CurrentColors.value.dynamic?.onSurfaceVariant
    ?: tokenColor(MollyOnSurfaceVariantLight, MollyOnSurfaceVariantDark, Color(0xFFB9C5DC), Color(0xFFBEBFC5))

fun outlineColor(): Color =
  CurrentColors.value.dynamic?.outline
    ?: tokenColor(MollyOutlineLight, MollyOutlineDark, Color(0xFF4D5C7A), Color(0xFF5C5E65))

fun outlineVariantColor(): Color =
  CurrentColors.value.dynamic?.outlineVariant
    ?: tokenColor(MollyOutlineVariantLight, MollyOutlineVariantDark, Color(0xFF34425E), Color(0xFF4D5059))

fun dialogContainerColor(): Color = surfaceContainerLowColor()

fun Modifier.themedBackground(baseTheme: DefaultTheme = CurrentColors.value.base, bgLayerSize: MutableState<IntSize>?, bgLayer: GraphicsLayer?, overrideColor: Color? = null): Modifier {
  return drawBehind {
    copyBackgroundToAppBar(bgLayerSize, bgLayer) {
      if (overrideColor != null) {
        drawRect(overrideColor)
      } else if (baseTheme == DefaultTheme.SIMPLEX) {
        drawRect(brush = themedBackgroundBrush())
      } else {
        drawRect(CurrentColors.value.colors.background)
      }
    }
  }
}

fun themedBackgroundBrush(): Brush = Brush.linearGradient(
  listOf(
    CurrentColors.value.colors.background.darker(0.4f),
    CurrentColors.value.colors.background.lighter(0.4f)
  ),
  Offset(0f, Float.POSITIVE_INFINITY),
  Offset(Float.POSITIVE_INFINITY, 0f)
)

val DEFAULT_PADDING = 16.dp
val DEFAULT_ONBOARDING_HORIZONTAL_PADDING = 24.dp
val DEFAULT_SPACE_AFTER_ICON = 4.dp
val DEFAULT_PADDING_HALF = DEFAULT_PADDING / 2
val DEFAULT_BOTTOM_PADDING = 48.dp
val DEFAULT_BOTTOM_BUTTON_PADDING = 20.dp
val DEFAULT_MIN_SECTION_ITEM_HEIGHT = 56.dp
val DEFAULT_MIN_SECTION_ITEM_PADDING_VERTICAL = 16.dp

val DEFAULT_WINDOW_WIDTH = 1366.dp
val DEFAULT_START_MODAL_WIDTH = 388.dp
val DEFAULT_MIN_CENTER_MODAL_WIDTH = 590.dp
val DEFAULT_END_MODAL_WIDTH = 388.dp
val DEFAULT_MAX_IMAGE_WIDTH = 500.dp

val DarkColorPalette = darkColors(
  primary = MollyPrimaryDark,
  primaryVariant = MollyPrimaryDark,
  secondary = MollySecondaryDark,
  secondaryVariant = MollySecondaryDark,
  background = MollyBackgroundDark,
  surface = MollySurfaceDark,
  error = MollyErrorDark,
  onPrimary = MollyOnPrimaryDark,
  onSecondary = MollyOnSecondaryDark,
  onBackground = MollyOnBackgroundDark,
  onSurface = MollyOnSurfaceDark,
  onError = MollyOnErrorDark,
)
val DarkColorPaletteApp = AppColors(
  title = MollyPrimaryDark,
  primaryVariant2 = MollySecondaryContainerDark,
  sentMessage = MollySentBubbleDark,
  sentQuote = MollySentQuoteDark,
  receivedMessage = MollyReceivedBubbleDark,
  receivedQuote = MollyReceivedQuoteDark,
)

val LightColorPalette = lightColors(
  primary = MollyPrimaryLight,
  primaryVariant = MollyPrimaryLight,
  secondary = MollySecondaryLight,
  secondaryVariant = MollySecondaryLight,
  background = MollyBackgroundLight,
  surface = MollySurfaceLight,
  error = MollyErrorLight,
  onPrimary = MollyOnPrimaryLight,
  onSecondary = MollyOnSecondaryLight,
  onBackground = MollyOnBackgroundLight,
  onSurface = MollyOnSurfaceLight,
  onError = MollyOnErrorLight,
)
val LightColorPaletteApp = AppColors(
  title = MollyPrimaryLight,
  primaryVariant2 = MollyPrimaryContainerLight,
  sentMessage = MollySentBubbleLight,
  sentQuote = MollySentQuoteLight,
  receivedMessage = MollyReceivedBubbleLight,
  receivedQuote = MollyReceivedQuoteLight,
)

val SimplexColorPalette = darkColors(
  primary = Color(0xFF8FB8FF),
  primaryVariant = Color(0xFF6DA4FF),
  secondary = Color(0xFFAEB9D6),
  secondaryVariant = Color(0xFF8895B8),
  background = Color(0xFF10182B),
  surface = Color(0xFF17213B),
  error = Color(0xFFFFB4AB),
  onPrimary = Color(0xFF10203E),
  onSecondary = Color(0xFF1A2238),
  onBackground = Color(0xFFE3E7F2),
  onSurface = Color(0xFFE3E7F2),
  onError = Color(0xFF690005),
)
val SimplexColorPaletteApp = AppColors(
  title = Color(0xFF8FB8FF),
  primaryVariant2 = Color(0xFF243553),
  sentMessage = Color(0xFF315FD1),
  sentQuote = Color(0xFF24489B),
  receivedMessage = Color(0xFF1E2A44),
  receivedQuote = Color(0xFF2A3A59),
)

val BlackColorPalette = darkColors(
  primary = Color(0xFF9CBFFF),
  primaryVariant = Color(0xFF9CBFFF),
  secondary = Color(0xFFAEB2BD),
  secondaryVariant = Color(0xFF8E929C),
  background = Color(0xFF070707),
  surface = Color(0xFF161617),
  error = Color(0xFFFFB4AB),
  onPrimary = Color(0xFF0F1D35),
  onSecondary = Color(0xFF1D2028),
  onBackground = Color(0xFFF2F1F4),
  onSurface = Color(0xFFF2F1F4),
  onError = Color(0xFF690005),
)
val BlackColorPaletteApp = AppColors(
  title = Color(0xFF9CBFFF),
  primaryVariant2 = Color(0xFF243747),
  sentMessage = Color(0xFF2C58C3),
  sentQuote = Color(0xFF21418F),
  receivedMessage = Color(0xFF1B1B1D),
  receivedQuote = Color(0xFF2A2A2E),
)

var systemInDarkThemeCurrently: Boolean = isInNightMode()

// Spec: spec/services/theme.md#CurrentColors
val CurrentColors: MutableStateFlow<ThemeManager.ActiveTheme> = MutableStateFlow(ThemeManager.currentColors(null, null, chatModel.currentUser.value?.uiThemes, appPreferences.themeOverrides.get()))

@Composable
fun isInDarkTheme(): Boolean = !CurrentColors.collectAsState().value.colors.isLight

@Composable
expect fun isSystemInDarkTheme(): Boolean

internal val LocalAppColors = staticCompositionLocalOf { LightColorPaletteApp }
internal val LocalAppWallpaper = staticCompositionLocalOf { AppWallpaper() }

val MaterialTheme.appColors: AppColors
  @Composable
  @ReadOnlyComposable
  get() = LocalAppColors.current

fun AppColors.updateColorsFrom(other: AppColors) {
  title = other.title
  primaryVariant2 = other.primaryVariant2
  sentMessage = other.sentMessage
  sentQuote = other.sentQuote
  receivedMessage = other.receivedMessage
  receivedQuote = other.receivedQuote
}

fun AppWallpaper.updateWallpaperFrom(other: AppWallpaper) {
  background = other.background
  tint = other.tint
  type = other.type
}

val MaterialTheme.wallpaper: AppWallpaper
  @Composable
  @ReadOnlyComposable
  get() = LocalAppWallpaper.current

fun reactOnDarkThemeChanges(isDark: Boolean) {
  systemInDarkThemeCurrently = isDark
  if (ChatController.appPrefs.currentTheme.get() == DefaultTheme.SYSTEM_THEME_NAME && CurrentColors.value.colors.isLight == isDark) {
    // Change active colors from light to dark and back based on system theme
    ThemeManager.applyTheme(DefaultTheme.SYSTEM_THEME_NAME)
  }
}

// Spec: spec/services/theme.md#SimpleXTheme
@Composable
fun SimpleXTheme(darkTheme: Boolean? = null, content: @Composable () -> Unit) {
// TODO: Fix preview working with dark/light theme

//  LaunchedEffect(darkTheme) {
//    // For preview
//    if (darkTheme != null)
//      CurrentColors.value = ThemeManager.currentColors(darkTheme, null, null, chatModel.currentUser.value?.uiThemes, appPreferences.themeOverrides.get())
//  }
  val systemDark = rememberUpdatedState(isSystemInDarkTheme())
  LaunchedEffect(Unit) {
    // snapshotFlow vs LaunchedEffect reduce number of recomposes
    snapshotFlow { systemDark.value }
      .collect {
        reactOnDarkThemeChanges(systemDark.value)
      }
  }
  val theme by CurrentColors.collectAsState()
  LaunchedEffect(Unit) {
    // snapshotFlow vs LaunchedEffect reduce number of recomposes when user is changed or it's themes
    snapshotFlow { chatModel.currentUser.value?.uiThemes }
      .collect {
        ThemeManager.applyTheme(appPrefs.currentTheme.get()!!)
      }
  }
  MaterialTheme(
    colors = theme.colors,
    typography = Typography,
    shapes = Shapes,
    content = {
      val density = Density(LocalDensity.current.density * desktopDensityScaleMultiplier, LocalDensity.current.fontScale * fontSizeMultiplier)
      val rememberedAppColors = remember {
        // Explicitly creating a new object here so we don't mutate the initial [appColors]
        // provided, and overwrite the values set in it.
        theme.appColors.copy()
      }.apply { updateColorsFrom(theme.appColors) }
      val rememberedWallpaper = remember {
        // Explicitly creating a new object here so we don't mutate the initial [wallpaper]
        // provided, and overwrite the values set in it.
        theme.wallpaper.copy()
      }.apply { updateWallpaperFrom(theme.wallpaper) }
      CompositionLocalProvider(
        LocalContentColor provides MaterialTheme.colors.onBackground,
        LocalAppColors provides rememberedAppColors,
        LocalAppWallpaper provides rememberedWallpaper,
        LocalDensity provides density,
        content = content
      )
    }
  )
}

@Composable
fun SimpleXThemeOverride(theme: ThemeManager.ActiveTheme, content: @Composable () -> Unit) {
  MaterialTheme(
    colors = theme.colors,
    typography = Typography,
    shapes = Shapes,
    content = {
      val rememberedAppColors = remember {
        // Explicitly creating a new object here so we don't mutate the initial [appColors]
        // provided, and overwrite the values set in it.
        theme.appColors.copy()
      }.apply { updateColorsFrom(theme.appColors) }
      val rememberedWallpaper = remember {
        // Explicitly creating a new object here so we don't mutate the initial [wallpaper]
        // provided, and overwrite the values set in it.
        theme.wallpaper.copy()
      }.apply { updateWallpaperFrom(theme.wallpaper) }
      CompositionLocalProvider(
        LocalContentColor provides MaterialTheme.colors.onBackground,
        LocalAppColors provides rememberedAppColors,
        LocalAppWallpaper provides rememberedWallpaper,
        content = content)
    }
  )
}
