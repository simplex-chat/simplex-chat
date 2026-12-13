package chat.simplex.common.views.chat.item

import androidx.compose.foundation.clickable
import androidx.compose.foundation.layout.*
import androidx.compose.material.*
import androidx.compose.ui.graphics.painter.Painter
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.runtime.Composable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalLayoutDirection
import androidx.compose.ui.semantics.Role
import androidx.compose.ui.semantics.contentDescription
import androidx.compose.ui.semantics.semantics
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.SpanStyle
import androidx.compose.ui.text.TextStyle
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.text.withStyle
import androidx.compose.desktop.ui.tooling.preview.Preview
import androidx.compose.ui.unit.Density
import androidx.compose.ui.unit.LayoutDirection
import androidx.compose.ui.unit.TextUnit
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import chat.simplex.common.model.*
import chat.simplex.common.platform.appPreferences
import chat.simplex.common.ui.theme.isInDarkTheme
import chat.simplex.common.views.helpers.generalGetString
import chat.simplex.res.*

@Composable
fun CIMetaView(
  chatItem: ChatItem,
  timedMessagesTTL: Int?,
  metaColor: Color = MaterialTheme.colors.secondary,
  paleMetaColor: Color = if (isInDarkTheme()) {
    metaColor.copy(
      red = metaColor.red * 0.67F,
      green = metaColor.green * 0.67F,
      blue = metaColor.red * 0.67F)
  } else {
    metaColor.copy(
      red = minOf(metaColor.red * 1.33F, 1F),
      green = minOf(metaColor.green * 1.33F, 1F),
      blue = minOf(metaColor.red * 1.33F, 1F))
  },
  showStatus: Boolean = true,
  showEdited: Boolean = true,
  showTimestamp: Boolean,
  showViaProxy: Boolean,
  lineHeightColor: Color = metaColor,
  timestampReplaced: Boolean = false,
  statusSpacer: Boolean = true,
  onExpand: (() -> Unit)? = null,
) {
  val timeStyle = LocalTextStyle.current.merge(chatTextStyle(12.sp, lineHeightColor))
  Row(Modifier.padding(start = 3.dp), verticalAlignment = Alignment.CenterVertically) {
    if (chatItem.isDeletedContent) {
      Text(
        chatItem.timestampText,
        color = metaColor,
        fontSize = 12.sp,
        modifier = Modifier.padding(start = 3.dp),
        style = timeStyle
      )
    } else {
      CIMetaText(
        chatItem.meta,
        timedMessagesTTL,
        encrypted = chatItem.encryptedFile,
        metaColor,
        paleMetaColor,
        timeStyle,
        showStatus = shownStatus(showStatus, chatItem.meta, showTimestamp),
        statusSpacer = statusSpacer,
        showEdited = showEdited,
        showViaProxy = showViaProxy,
        showTimestamp = showTimestamp && !timestampReplaced,
        layout = LocalChatLayout.current,
        signedFileVerified = chatItem.file?.loaded,
        onExpand = onExpand
      )
    }
  }
}

@Composable
// changing this function requires updating reserveSpaceForMeta
private fun CIMetaText(
  meta: CIMeta,
  chatTTL: Int?,
  encrypted: Boolean?,
  color: Color,
  paleColor: Color,
  timeStyle: TextStyle,
  showStatus: Boolean = true,
  statusSpacer: Boolean = true,
  showEdited: Boolean = true,
  showTimestamp: Boolean,
  layout: ChatLayoutMode,
  showViaProxy: Boolean,
  signedFileVerified: Boolean?,
  onExpand: (() -> Unit)?,
) {
  val showSignature = appPreferences.privacyShowSignature.state.value
  val showEncryption = appPreferences.privacyShowEncryption.state.value
  if (showEdited && meta.itemEdited) {
    StatusIconText(painterResource(MR.images.ic_edit), color)
  }
  if (meta.disappearing) {
    StatusIconText(painterResource(MR.images.ic_timer), color)
    val ttl = meta.itemTimed?.ttl
    if (ttl != chatTTL) {
      Text(shortTimeText(ttl), color = color, fontSize = 12.sp, style = timeStyle)
    }
  }
  if (showViaProxy && meta.sentViaProxy == true) {
    Spacer(Modifier.width(4.dp))
    Icon(painterResource(MR.images.ic_arrow_forward), null, Modifier.height(17.dp), tint = MaterialTheme.colors.secondary)
  }
  if (showStatus && (statusSpacer || meta.statusIcon(MaterialTheme.colors.primary, color, paleColor) != null)) {
    Spacer(Modifier.width(4.dp))
    val statusIcon = meta.statusIcon(MaterialTheme.colors.primary, color, paleColor)
    if (statusIcon != null) {
      val (icon, statusColor) = statusIcon
      if (meta.tallStatusIcon) {
        Icon(painterResource(icon), null, Modifier.height(17.dp), tint = statusColor)
      } else {
        StatusIconText(painterResource(icon), statusColor)
      }
    } else if (!meta.disappearing) {
      StatusIconText(painterResource(MR.images.ic_circle_filled), Color.Transparent)
    }
  }
  if (encrypted != null && showEncryption) {
    Spacer(Modifier.width(4.dp))
    StatusIconText(painterResource(if (encrypted) MR.images.ic_lock else MR.images.ic_lock_open_right), color)
  }
  if (showSignature && meta.msgVerified?.verified == true && signedFileVerified != false) {
    Spacer(Modifier.width(4.dp))
    StatusIconText(painterResource(MR.images.ic_verified), color)
  } else if (meta.msgVerified is MsgVerified.SigMissing) {
    Spacer(Modifier.width(4.dp))
    StatusIconText(painterResource(MR.images.ic_verified_missing), Color.Red)
  }

  if (layout == ChatLayoutMode.Terminal && meta.isLive) {
    Spacer(Modifier.width(4.dp))
    Text(stringResource(MR.strings.live), color = color, fontSize = 12.sp, maxLines = 1, style = timeStyle)
  }
  if (showTimestamp) {
    Spacer(Modifier.width(4.dp))
    Text(meta.timestampText, color = color, fontSize = 12.sp, maxLines = 1, overflow = TextOverflow.Ellipsis, style = timeStyle)
  }
  if (onExpand != null) {
    Spacer(Modifier.width(4.dp))
    Box(Modifier.size(12.dp), contentAlignment = Alignment.Center) {
      StatusIconText(painterResource(MR.images.ic_open_in_full), MaterialTheme.colors.primary)
      val label = stringResource(MR.strings.full_screen_view)
      Box(Modifier.offset((-18).dp, (-18).dp).requiredSize(48.dp).clickable(role = Role.Button, onClick = onExpand).semantics { contentDescription = label })
    }
  }
}

fun reserveSpaceForMeta(
  meta: CIMeta,
  chatTTL: Int?,
  encrypted: Boolean?,
  secondaryColor: Color,
  showStatus: Boolean = true,
  showEdited: Boolean = true,
  showViaProxy: Boolean = false,
  showTimestamp: Boolean,
  layout: ChatLayoutMode = ChatLayoutMode.Classic,
  signedFileVerified: Boolean? = null
): String = buildString {
  reserveSpaceForMeta(meta, chatTTL, encrypted, secondaryColor, showStatus, showEdited, showViaProxy, showTimestamp, layout, signedFileVerified, expandIcon = false, tallIconSpace = "", spaces = { append(it) }, text = { append(it) })
}

// the conditions in this function should match CIMetaText
private fun reserveSpaceForMeta(
  meta: CIMeta,
  chatTTL: Int?,
  encrypted: Boolean?,
  secondaryColor: Color,
  showStatus: Boolean,
  showEdited: Boolean,
  showViaProxy: Boolean,
  showTimestamp: Boolean,
  layout: ChatLayoutMode,
  signedFileVerified: Boolean?,
  expandIcon: Boolean,
  tallIconSpace: String,
  spaces: (String) -> Unit,
  text: (String) -> Unit
) {
  val showSignature = appPreferences.privacyShowSignature.state.value
  val showEncryption = appPreferences.privacyShowEncryption.state.value
  val iconSpace = " \u00A0\u00A0\u00A0"
  val whiteSpace = "\u00A0"
  if (!showTimestamp) spaces(iconSpace)
  var space: String? = null

  fun appendSpace() {
    space?.let(spaces)
    space = null
  }

  if (showEdited && meta.itemEdited) {
    spaces(iconSpace)
  }
  if (meta.itemTimed != null) {
    spaces(iconSpace)
    val ttl = meta.itemTimed.ttl
    if (ttl != chatTTL) {
      text(shortTimeText(ttl))
    }
    space = whiteSpace
  }
  if (showViaProxy && meta.sentViaProxy == true) {
    appendSpace()
    spaces(iconSpace + tallIconSpace)
  }
  if (showStatus) {
    appendSpace()
    if (meta.statusIcon(secondaryColor) != null) {
      spaces(if (meta.tallStatusIcon) iconSpace + tallIconSpace else iconSpace)
    } else if (!meta.disappearing) {
      spaces(iconSpace)
    }
    space = whiteSpace
  }

  if (encrypted != null && showEncryption) {
    appendSpace()
    spaces(iconSpace)
    space = whiteSpace
  }
  if ((showSignature && meta.msgVerified?.verified == true && signedFileVerified != false) || meta.msgVerified is MsgVerified.SigMissing) {
    appendSpace()
    spaces(iconSpace)
    space = whiteSpace
  }
  if (layout == ChatLayoutMode.Terminal && meta.isLive) {
    appendSpace()
    text(generalGetString(MR.strings.live))
    space = whiteSpace
  }
  if (showTimestamp) {
    appendSpace()
    text(meta.timestampText)
    space = whiteSpace
  }
  if (expandIcon) {
    appendSpace()
    spaces(iconSpace)
  }
}

@Composable
fun metaReserveCopy(
  meta: CIMeta,
  chatTTL: Int?,
  encrypted: Boolean?,
  signedFileVerified: Boolean?,
  secondaryColor: Color,
  showStatus: Boolean = true,
  showEdited: Boolean = true,
  showViaProxy: Boolean,
  showTimestamp: Boolean,
  breakBefore: Boolean = false,
  expandIcon: Boolean = false
): AnnotatedString =
  metaReserveCopy(
    meta, chatTTL, encrypted, signedFileVerified, secondaryColor, shownStatus(showStatus, meta, showTimestamp), showEdited, showViaProxy, showTimestamp,
    layout = LocalChatLayout.current,
    density = LocalDensity.current,
    bodyFontSize = MaterialTheme.typography.body1.fontSize,
    direction = LocalLayoutDirection.current,
    breakBefore = breakBefore,
    expandIcon = expandIcon
  )

fun metaReserveCopy(
  meta: CIMeta,
  chatTTL: Int?,
  encrypted: Boolean?,
  signedFileVerified: Boolean?,
  secondaryColor: Color,
  showStatus: Boolean,
  showEdited: Boolean,
  showViaProxy: Boolean,
  showTimestamp: Boolean,
  layout: ChatLayoutMode = ChatLayoutMode.Classic,
  density: Density,
  bodyFontSize: TextUnit,
  direction: LayoutDirection,
  breakBefore: Boolean = false,
  expandIcon: Boolean = false
): AnnotatedString {
  val spaceStyle = SpanStyle(fontSize = with(density) { bodyFontSize.value.dp.toSp() }, fontWeight = FontWeight.Normal)
  val textStyle = SpanStyle(fontSize = 12.sp, fontWeight = FontWeight.Normal)
  return buildAnnotatedString {
    append((if (breakBefore) " " else "\u2060") + if (direction == LayoutDirection.Ltr) "\u200E" else "\u200F")
    reserveSpaceForMeta(
      meta, chatTTL, encrypted, secondaryColor, showStatus, showEdited, showViaProxy, showTimestamp, layout, signedFileVerified, expandIcon, tallIconSpace = "\u00A0",
      spaces = { withStyle(spaceStyle) { append(it.replace(' ', '\u00A0')) } },
      text = { withStyle(textStyle) { append(it.replace(' ', '\u00A0')) } }
    )
  }
}

@Composable
fun shownStatus(showStatus: Boolean, meta: CIMeta, showTimestamp: Boolean): Boolean =
  showStatus && (LocalChatLayout.current != ChatLayoutMode.Terminal || terminalShowsStatus(meta.itemStatus, showTimestamp))

private val CIMeta.tallStatusIcon: Boolean get() =
  itemStatus is CIStatus.SndSent || itemStatus is CIStatus.SndRcvd

@Composable
private fun StatusIconText(icon: Painter, color: Color) {
  Icon(icon, null, Modifier.height(12.dp), tint = color)
}

@Preview
@Composable
fun PreviewCIMetaView() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello"
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewUnread() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello",
      status = CIStatus.RcvNew()
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewSendFailed() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello",
      status = CIStatus.CISSndError(SndError.Other("CMD SYNTAX"))
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewSendNoAuth() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello", status = CIStatus.SndErrorAuth()
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewSendSent() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello", status = CIStatus.SndSent(SndCIStatusProgress.Complete)
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewEdited() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello",
      itemEdited = true
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewEditedUnread() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectRcv(), previewDate, "hello",
      itemEdited = true,
      status= CIStatus.RcvNew()
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewEditedSent() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getSampleData(
      1, CIDirection.DirectSnd(), previewDate, "hello",
      itemEdited = true,
      status= CIStatus.SndSent(SndCIStatusProgress.Complete)
    ),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}

@Preview
@Composable
fun PreviewCIMetaViewDeletedContent() = BubblePreview {
  CIMetaView(
    chatItem = ChatItem.getDeletedContentSampleData(ts = previewDate),
    null,
    showViaProxy = false,
    showTimestamp = true
  )
}
