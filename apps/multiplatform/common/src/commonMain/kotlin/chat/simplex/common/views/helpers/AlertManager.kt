package chat.simplex.common.views.helpers

import androidx.compose.foundation.clickable
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.shape.CornerSize
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.InlineTextContent
import androidx.compose.foundation.text.appendInlineContent
import androidx.compose.foundation.text.selection.SelectionContainer
import androidx.compose.foundation.verticalScroll
import androidx.compose.material.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.*
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.Shape
import androidx.compose.ui.input.pointer.PointerIcon
import androidx.compose.ui.input.pointer.pointerHoverIcon
import androidx.compose.ui.platform.LocalClipboardManager
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.platform.LocalUriHandler
import androidx.compose.ui.text.AnnotatedString
import androidx.compose.ui.text.Placeholder
import androidx.compose.ui.text.PlaceholderVerticalAlign
import androidx.compose.ui.text.buildAnnotatedString
import androidx.compose.ui.text.font.FontWeight
import androidx.compose.ui.text.style.TextAlign
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.*
import chat.simplex.common.model.ChatModel
import chat.simplex.common.model.LocalBadge
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.*
import chat.simplex.res.*
import dev.icerock.moko.resources.StringResource
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import kotlinx.coroutines.delay
import kotlinx.coroutines.flow.MutableStateFlow

class AlertManager {
  // Don't use mutableStateOf() here, because it produces this if showing from SimpleXAPI.startChat():
  // java.lang.IllegalStateException: Reading a state that was created after the snapshot was taken or in a snapshot that has not yet been applied
  private var alertViews = MutableStateFlow(listOf<(@Composable () -> Unit)>())

  fun showAlert(alert: @Composable () -> Unit) {
    Log.d(TAG, "AlertManager.showAlert")
    alertViews.value += alert
  }

  fun hideAlert() {
    alertViews.value = ArrayList(alertViews.value).also { it.removeLastOrNull() }
  }

  fun hideAllAlerts() {
    alertViews.value = listOf()
  }

  fun hasAlertsShown() = alertViews.value.isNotEmpty()

  fun showAlertDialogButtons(
    title: String,
    text: String? = null,
    buttons: @Composable () -> Unit,
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = this::hideAlert,
        title = alertTitle(title),
        buttons = {
          AlertContent(text, null, extraPadding = true) {
            buttons()
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertDialogButtonsColumn(
    title: String,
    text: String? = null,
    textAlign: TextAlign = TextAlign.Center,
    dismissible: Boolean = true,
    onDismissRequest: (() -> Unit)? = null,
    hostDevice: Pair<Long?, String>? = null,
    belowTextContent: @Composable (() -> Unit) = {},
    // When false, [text] is rendered as literal text — use for user-controlled content.
    parseHtml: Boolean = true,
    onCopy: (() -> Unit)? = null,
    textMaxLines: Int = Int.MAX_VALUE,
    buttons: @Composable () -> Unit,
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = { onDismissRequest?.invoke(); if (dismissible) hideAlert() },
        title = alertTitle(title),
        buttons = {
          if (parseHtml) {
            AlertContent(text, hostDevice, extraPadding = true, textAlign = textAlign, belowTextContent = belowTextContent, onCopy = onCopy, textMaxLines = textMaxLines) {
              buttons()
            }
          } else {
            AlertContent(text?.let { AnnotatedString(it) }, hostDevice, extraPadding = true, onCopy = onCopy) {
              buttons()
            }
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertDialogButtonsColumn(
    title: String,
    text: AnnotatedString,
    onDismissRequest: (() -> Unit)? = null,
    hostDevice: Pair<Long?, String>? = null,
    buttons: @Composable () -> Unit,
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = { onDismissRequest?.invoke(); hideAlert() },
        title = alertTitle(title),
        buttons = {
          AlertContent(text, hostDevice, extraPadding = true) {
            buttons()
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertDialog(
    title: String,
    text: String? = null,
    confirmText: String = generalGetString(MR.strings.ok),
    onConfirm: (() -> Unit)? = null,
    dismissText: String = generalGetString(MR.strings.cancel_verb),
    onDismiss: (() -> Unit)? = null,
    onDismissRequest: (() -> Unit)? = null,
    destructive: Boolean = false,
    hostDevice: Pair<Long?, String>? = null,
    // When false, [text] is rendered as literal text — use for user-controlled content.
    parseHtml: Boolean = true,
    onCopy: (() -> Unit)? = null,
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = { onDismissRequest?.invoke(); hideAlert() },
        title = alertTitle(title),
        buttons = {
          val buttonRow: @Composable () -> Unit = {
            Row(
              Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING),
              horizontalArrangement = Arrangement.SpaceBetween
            ) {
              val focusRequester = remember { FocusRequester() }
              LaunchedEffect(Unit) {
                // Wait before focusing to prevent auto-confirming if a user used Enter key on hardware keyboard
                delay(200)
                focusRequester.requestFocus()
              }
              TextButton(onClick = {
                onDismiss?.invoke()
                hideAlert()
              }) { Text(dismissText) }
              TextButton(onClick = {
                onConfirm?.invoke()
                hideAlert()
              }, Modifier.focusRequester(focusRequester)) { Text(confirmText, color = if (destructive) MaterialTheme.colors.error else Color.Unspecified) }
            }
          }
          if (parseHtml) {
            AlertContent(text, hostDevice, true, onCopy = onCopy, content = buttonRow)
          } else {
            AlertContent(text?.let { AnnotatedString(it) }, hostDevice, true, onCopy = onCopy, content = buttonRow)
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertDialogStacked(
    title: String,
    text: String? = null,
    confirmText: String = generalGetString(MR.strings.ok),
    onConfirm: (() -> Unit)? = null,
    dismissText: String = generalGetString(MR.strings.cancel_verb),
    onDismiss: (() -> Unit)? = null,
    onDismissRequest: (() -> Unit)? = null,
    destructive: Boolean = false
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = { onDismissRequest?.invoke(); hideAlert() },
        title = alertTitle(title),
        buttons = {
          AlertContent(text, null) {
            Column(
              Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING_HALF).padding(top = DEFAULT_PADDING, bottom = 2.dp),
              horizontalAlignment = Alignment.CenterHorizontally
            ) {
              TextButton(onClick = {
                onDismiss?.invoke()
                hideAlert()
              }) { Text(dismissText) }
              TextButton(onClick = {
                onConfirm?.invoke()
                hideAlert()
              }) { Text(confirmText, color = if (destructive) Color.Red else Color.Unspecified, textAlign = TextAlign.End) }
            }
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertMsg(
    title: String, text: String? = null,
    confirmText: String = generalGetString(MR.strings.ok),
    onConfirm: (() -> Unit)? = null,
    hostDevice: Pair<Long?, String>? = null,
    shareText: Boolean? = null
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = this::hideAlert,
        title = alertTitle(title),
        buttons = {
          AlertContent(text, hostDevice, extraPadding = true) {
            val focusRequester = remember { FocusRequester() }
            LaunchedEffect(Unit) {
              // Wait before focusing to prevent auto-confirming if a user used Enter key on hardware keyboard
              delay(200)
              focusRequester.requestFocus()
            }
            // Can pass shareText = false to prevent showing Share button if it's needed in a specific case
            val showShareButton = text != null && (shareText == true || (shareText == null && text.length > 500))
            Row(
              Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING),
              horizontalArrangement = if (showShareButton) Arrangement.SpaceBetween else Arrangement.Center
            ) {
              val clipboard = LocalClipboardManager.current
              if (showShareButton && text != null) {
                TextButton(onClick = {
                  clipboard.shareText(text)
                  hideAlert()
                }) { Text(stringResource(MR.strings.share_verb)) }
              }
              TextButton(
                onClick = {
                  onConfirm?.invoke()
                  hideAlert()
                },
                Modifier.focusRequester(focusRequester)
              ) {
                Text(confirmText, color = Color.Unspecified)
              }
            }
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertMsgWithProgress(
    title: String,
    text: String? = null,
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = this::hideAlert,
        title = alertTitle(title),
        buttons = {
          AlertContent(text, null) {
            Box(Modifier.fillMaxWidth().height(72.dp).padding(bottom = DEFAULT_PADDING * 2), contentAlignment = Alignment.Center) {
              CircularProgressIndicator(Modifier.size(36.dp).padding(4.dp), color = MaterialTheme.colors.secondary, strokeWidth = 3.dp)
            }
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  fun showAlertMsg(
    title: StringResource,
    text: StringResource? = null,
    confirmText: StringResource = MR.strings.ok,
    onConfirm: (() -> Unit)? = null,
    hostDevice: Pair<Long?, String>? = null,
  ) = showAlertMsg(generalGetString(title), if (text != null) generalGetString(text) else null, generalGetString(confirmText), onConfirm, hostDevice)

  fun showOpenChatAlert(
    profileName: String,
    profileFullName: String,
    profileImage: @Composable () -> Unit,
    profileBadge: LocalBadge? = null,
    nameCaption: String? = null,
    subtitle: String? = null,
    information: String? = null,
    secondaryInformation: Boolean = false,
    confirmText: String? = generalGetString(MR.strings.connect_plan_open_chat),
    onConfirm: (() -> Unit)? = null,
    connectOtherButton: String? = null,
    onConnectOther: (() -> Unit)? = null,
    dismissText: String = generalGetString(MR.strings.cancel_verb),
    onDismiss: (() -> Unit)? = null,
  ) {
    showAlert {
      AlertDialogWithUriHandler(
        onDismissRequest = {
          onDismiss?.invoke()
          hideAlert()
        },
        buttons = {
          AlertContent(text = null as String?, null) {
            Column(
              Modifier
                .padding(top = DEFAULT_PADDING_HALF)
                .width(360.dp),
              verticalArrangement = Arrangement.SpaceEvenly
            ) {
              Column(
                Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING),
                horizontalAlignment = Alignment.CenterHorizontally
              ) {
                Box(Modifier.centeredIn(138.dp)) {
                  profileImage()
                }
                Spacer(Modifier.height(DEFAULT_PADDING_HALF))
                val nameFontSize = MaterialTheme.typography.h4.fontSize
                Text(
                  buildAnnotatedString {
                    append(profileName)
                    if (profileBadge != null) {
                      append(" ")
                      appendInlineContent(id = "nameBadge")
                    }
                  },
                  inlineContent =
                    if (profileBadge != null) mapOf("nameBadge" to nameBadgeInline(profileBadge, nameFontSize)) else emptyMap(),
                  textAlign = TextAlign.Center,
                  style = MaterialTheme.typography.h4,
                  lineHeight = 20.sp,
                  fontWeight = FontWeight.SemiBold,
                  maxLines = 2,
                  modifier = Modifier.fillMaxWidth()
                )

                if (nameCaption != null) {
                  Spacer(Modifier.height(DEFAULT_PADDING_HALF))
                  Text(
                    nameCaption,
                    textAlign = TextAlign.Center,
                    style = MaterialTheme.typography.body2,
                    color = MaterialTheme.colors.secondary,
                    maxLines = 1,
                    modifier = Modifier.fillMaxWidth()
                  )
                }
                if (profileFullName.isNotEmpty() && profileFullName != profileName) {
                  Spacer(Modifier.height(DEFAULT_PADDING_HALF))
                  Text(
                    profileFullName,
                    textAlign = TextAlign.Center,
                    style = MaterialTheme.typography.body2,
                    maxLines = 2,
                    modifier = Modifier.fillMaxWidth()
                  )
                }
                if (subtitle != null) {
                  Spacer(Modifier.height(DEFAULT_PADDING_HALF))
                  Text(
                    subtitle,
                    textAlign = TextAlign.Center,
                    style = MaterialTheme.typography.body2,
                    color = MaterialTheme.colors.secondary,
                    maxLines = 3,
                    modifier = Modifier.fillMaxWidth()
                  )
                }
                if (information != null) {
                  Spacer(Modifier.height(DEFAULT_PADDING_HALF))
                  Text(
                    information,
                    textAlign = TextAlign.Center,
                    style = MaterialTheme.typography.body2,
                    color = if (secondaryInformation) MaterialTheme.colors.secondary else Color.Unspecified,
                    maxLines = 3,
                    modifier = Modifier.fillMaxWidth()
                  )
                }
              }

              Column(
                Modifier.fillMaxWidth().padding(horizontal = DEFAULT_PADDING_HALF).padding(top = DEFAULT_PADDING, bottom = 2.dp),
                horizontalAlignment = Alignment.CenterHorizontally
              ) {
                val focusRequester = remember { FocusRequester() }
                LaunchedEffect(Unit) {
                  // Wait before focusing to prevent auto-confirming if a user used Enter key on hardware keyboard
                  delay(200)
                  focusRequester.requestFocus()
                }
                if (confirmText != null && onConfirm != null) {
                  TextButton(onClick = {
                    onConfirm.invoke()
                    hideAlert()
                  }, Modifier.focusRequester(focusRequester)) {
                    Text(confirmText)
                  }
                }
                if (connectOtherButton != null && onConnectOther != null) {
                  TextButton(onClick = {
                    onConnectOther.invoke()
                    hideAlert()
                  }) {
                    Text(connectOtherButton)
                  }
                }
                TextButton(onClick = {
                  onDismiss?.invoke()
                  hideAlert()
                }, if (confirmText == null) Modifier.focusRequester(focusRequester) else Modifier) {
                  Text(dismissText)
                }
              }
            }
          }
        },
        shape = RoundedCornerShape(corner = CornerSize(25.dp))
      )
    }
  }

  @Composable
  fun showInView() {
    alertViews.collectAsState().value.lastOrNull()?.invoke()
  }

  companion object {
    val shared = AlertManager()
    val privacySensitive = AlertManager()
  }
}

@Composable
private fun AlertDialogWithUriHandler(onDismissRequest: () -> Unit, title: (@Composable () -> Unit)? = null, buttons: @Composable () -> Unit, shape: Shape) {
  val uriHandler = LocalUriHandler.current
  AlertDialog(
    onDismissRequest = onDismissRequest,
    title = title,
    buttons = { CompositionLocalProvider(LocalUriHandler provides uriHandler, content = buttons) },
    shape = shape
  )
}

private fun alertTitle(title: String): (@Composable () -> Unit)? {
  return {
    Text(
      title,
      Modifier.fillMaxWidth(),
      textAlign = TextAlign.Center,
      fontSize = 20.sp
    )
  }
}

@Composable
private fun AlertContent(
  text: String?,
  hostDevice: Pair<Long?, String>?,
  extraPadding: Boolean = false,
  textAlign: TextAlign = TextAlign.Center,
  belowTextContent: @Composable (() -> Unit) = {},
  onCopy: (() -> Unit)? = null,
  textMaxLines: Int = Int.MAX_VALUE,
  content: @Composable (() -> Unit)
) {
  BoxWithConstraints {
    Column(
      Modifier
        .padding(bottom = if (appPlatform.isDesktop) DEFAULT_PADDING else DEFAULT_PADDING_HALF)
    ) {
      if (appPlatform.isDesktop) {
        HostDeviceTitle(hostDevice, extraPadding = extraPadding)
      } else {
        Spacer(Modifier.size(DEFAULT_PADDING_HALF))
      }
      CompositionLocalProvider(LocalContentAlpha provides ContentAlpha.high) {
        if (text != null) {
          Column(Modifier.heightIn(max = this@BoxWithConstraints.maxHeight * 0.7f)
            .padding(start = DEFAULT_PADDING, end = DEFAULT_PADDING)
            .verticalScroll(rememberScrollState())
          ) {
            SelectionContainer {
              Text(
                withCopyIcon(escapedHtmlToAnnotatedString(text, LocalDensity.current), onCopy),
                Modifier.fillMaxWidth(),
                fontSize = 16.sp,
                textAlign = textAlign,
                color = MaterialTheme.colors.secondary,
                overflow = TextOverflow.Ellipsis,
                maxLines = textMaxLines,
                inlineContent = copyIconContent(onCopy)
              )
            }
            belowTextContent()
            Spacer(Modifier.height(DEFAULT_PADDING * 1.5f))
          }
        }
      }
      content()
    }
  }
}

@Composable
private fun AlertContent(text: AnnotatedString?, hostDevice: Pair<Long?, String>?, extraPadding: Boolean = false, onCopy: (() -> Unit)? = null, content: @Composable (() -> Unit)) {
  BoxWithConstraints {
    Column(
      Modifier
        .verticalScroll(rememberScrollState())
        .padding(bottom = if (appPlatform.isDesktop) DEFAULT_PADDING else DEFAULT_PADDING_HALF)
    ) {
      if (appPlatform.isDesktop) {
        HostDeviceTitle(hostDevice, extraPadding = extraPadding)
      } else {
        Spacer(Modifier.size(DEFAULT_PADDING_HALF))
      }
      CompositionLocalProvider(LocalContentAlpha provides ContentAlpha.high) {
        if (text != null) {
          Column(
            Modifier.heightIn(max = this@BoxWithConstraints.maxHeight * 0.7f)
              .verticalScroll(rememberScrollState())
          ) {
            SelectionContainer {
              Text(
                withCopyIcon(text, onCopy),
                Modifier.fillMaxWidth().padding(start = DEFAULT_PADDING, end = DEFAULT_PADDING, bottom = DEFAULT_PADDING * 1.5f),
                fontSize = 16.sp,
                textAlign = TextAlign.Center,
                color = MaterialTheme.colors.secondary,
                inlineContent = copyIconContent(onCopy)
              )
            }
          }
        }
      }
      content()
    }
  }
}

private fun withCopyIcon(text: AnnotatedString, onCopy: (() -> Unit)?): AnnotatedString =
  if (onCopy == null) text else buildAnnotatedString {
    append(text)
    append("\u00A0")
    appendInlineContent(id = "copyIcon", alternateText = generalGetString(MR.strings.copy_verb))
  }

private fun copyIconContent(onCopy: (() -> Unit)?): Map<String, InlineTextContent> =
  if (onCopy == null) emptyMap() else mapOf(
    "copyIcon" to InlineTextContent(Placeholder(18.sp, 18.sp, PlaceholderVerticalAlign.TextCenter)) {
      Icon(
        painterResource(MR.images.ic_content_copy),
        stringResource(MR.strings.copy_verb),
        Modifier.pointerHoverIcon(PointerIcon.Hand).clickable(onClick = onCopy),
        tint = MaterialTheme.colors.primary
      )
    }
  )

fun hostDevice(rhId: Long?): Pair<Long?, String>? = if (rhId == null && chatModel.remoteHosts.isNotEmpty()) {
  null to ChatModel.controller.appPrefs.deviceNameForRemoteAccess.get()!!
} else if (rhId == null) {
  null
} else {
  rhId to (chatModel.remoteHosts.firstOrNull { it.remoteHostId == rhId }?.hostDeviceName?.ifEmpty { rhId.toString() } ?: rhId.toString())
}

@Composable
private fun HostDeviceTitle(hostDevice: Pair<Long?, String>?, extraPadding: Boolean = false) {
  if (hostDevice != null) {
    Row(Modifier.fillMaxWidth().padding(top = 5.dp, bottom = if (extraPadding) DEFAULT_PADDING * 2 else DEFAULT_PADDING_HALF), verticalAlignment = Alignment.CenterVertically, horizontalArrangement = Arrangement.Center) {
      Icon(painterResource(if (hostDevice.first == null) MR.images.ic_desktop else MR.images.ic_smartphone_300), null, Modifier.size(15.dp), tint = MaterialTheme.colors.secondary)
      Spacer(Modifier.width(10.dp))
      Text(hostDevice.second, color = MaterialTheme.colors.secondary)
    }
  } else {
    Spacer(Modifier.height(if (extraPadding) DEFAULT_PADDING * 2 else 0.dp))
  }
}

@Composable
fun AlertPreview(alertManager: AlertManager = AlertManager.shared, show: () -> Unit) = SimpleXTheme {
  remember { show() }
  DisposableEffect(Unit) {
    onDispose { alertManager.hideAllAlerts() }
  }
  Box(Modifier.fillMaxSize()) {
    alertManager.showInView()
  }
}
