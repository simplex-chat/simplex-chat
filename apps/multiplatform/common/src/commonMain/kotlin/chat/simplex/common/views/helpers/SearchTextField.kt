package chat.simplex.common.views.helpers

import androidx.compose.foundation.background
import androidx.compose.foundation.interaction.MutableInteractionSource
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.shape.CircleShape
import androidx.compose.foundation.text.*
import androidx.compose.material.*
import androidx.compose.material.TextFieldDefaults.textFieldWithLabelPadding
import androidx.compose.runtime.*
import androidx.compose.runtime.saveable.rememberSaveable
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.focus.FocusRequester
import androidx.compose.ui.focus.focusRequester
import androidx.compose.ui.graphics.*
import androidx.compose.ui.platform.LocalFocusManager
import androidx.compose.ui.platform.LocalSoftwareKeyboardController
import dev.icerock.moko.resources.compose.painterResource
import dev.icerock.moko.resources.compose.stringResource
import androidx.compose.ui.text.input.*
import androidx.compose.ui.text.style.TextOverflow
import androidx.compose.ui.unit.*
import chat.simplex.common.platform.*
import chat.simplex.common.ui.theme.onSurfaceVariantColor
import chat.simplex.common.ui.theme.surfaceVariantColor
import chat.simplex.res.*
import kotlinx.coroutines.delay
import kotlinx.coroutines.flow.filter
import kotlinx.coroutines.launch

@Composable
fun SearchTextField(
  modifier: Modifier,
  alwaysVisible: Boolean,
  searchText: MutableState<TextFieldValue> = rememberSaveable(stateSaver = TextFieldValue.Saver) { mutableStateOf(TextFieldValue("")) },
  placeholder: String = stringResource(MR.strings.search_verb),
  enabled: Boolean = true,
  trailingContent: @Composable (() -> Unit)? = null,
  reducedCloseButtonPadding: Dp = 8.dp,
  onValueChange: (String) -> Unit
) {
  val focusRequester = remember { FocusRequester() }
  val focusManager = LocalFocusManager.current
  val keyboard = LocalSoftwareKeyboardController.current

  if (!alwaysVisible) {
    LaunchedEffect(Unit) {
      focusRequester.requestFocus()
      delay(200)
      keyboard?.show()
    }
  }
  if (appPlatform.isAndroid) {
    LaunchedEffect(Unit) {
      val modalCountOnOpen = ModalManager.start.modalCount.value
      launch {
        snapshotFlow { ModalManager.start.modalCount.value }
          .filter { it > modalCountOnOpen }
          .collect {
            keyboard?.hide()
          }
      }
    }
    KeyChangeEffect(chatModel.chatId.value) {
      if (chatModel.chatId.value != null) {
        // Delay is needed here because when ChatView is being opened and keyboard is hiding, bottom sheet (to choose attachment) is visible on a screen
        delay(300)
        keyboard?.hide()
      }
    }
  }

  val colors = TextFieldDefaults.textFieldColors(
    backgroundColor = Color.Unspecified,
    textColor = MaterialTheme.colors.onBackground,
    cursorColor = MaterialTheme.colors.primary,
    focusedIndicatorColor = Color.Unspecified,
    unfocusedIndicatorColor = Color.Unspecified,
    disabledIndicatorColor = Color.Unspecified,
    placeholderColor = onSurfaceVariantColor(),
  )
  val shape = CircleShape
  val interactionSource = remember { MutableInteractionSource() }
  val textStyle = MaterialTheme.typography.body1.copy(color = MaterialTheme.colors.onBackground)
  // sizing is done differently on Android and desktop in order to have the same height of search and compose view on desktop
  // see PlatformTextField.desktop + SendMsgView
  val padding = if (appPlatform.isAndroid) PaddingValues() else PaddingValues(top = 3.dp, bottom = 4.dp)
  BasicTextField(
    value = searchText.value,
    modifier = modifier
      .background(surfaceVariantColor(), shape)
      .focusRequester(focusRequester)
      .padding(padding)
      .defaultMinSize(
        minWidth = 140.dp,
        minHeight = if (appPlatform.isAndroid) 40.dp else 40.dp
      ),
    onValueChange = {
      searchText.value = it
      onValueChange(it.text)
    },
    enabled = rememberUpdatedState(enabled).value,
    cursorBrush = SolidColor(colors.cursorColor(false).value),
    visualTransformation = VisualTransformation.None,
    keyboardOptions = KeyboardOptions(imeAction = ImeAction.Search),
    singleLine = true,
    textStyle = textStyle,
    interactionSource = interactionSource,
    decorationBox = @Composable { innerTextField ->
      TextFieldDefaults.TextFieldDecorationBox(
        value = searchText.value.text,
        innerTextField = innerTextField,
        placeholder = {
          Text(placeholder, style = textStyle.copy(color = onSurfaceVariantColor()), maxLines = 1, overflow = TextOverflow.Ellipsis)
        },
        trailingIcon = if (searchText.value.text.isNotEmpty() || trailingContent != null) {{
          Row(
            verticalAlignment = Alignment.CenterVertically,
            modifier = Modifier.offset(x = reducedCloseButtonPadding)
          ) {
            if (searchText.value.text.isNotEmpty()) {
              IconButton({
                if (alwaysVisible) {
                  keyboard?.hide()
                  focusManager.clearFocus()
                }
                searchText.value = TextFieldValue("")
                onValueChange("")
              }) {
                Icon(painterResource(MR.images.ic_close), stringResource(MR.strings.icon_descr_close_button), tint = MaterialTheme.colors.primary)
              }
            }
            trailingContent?.invoke()
          }
        }} else null,
        singleLine = true,
        enabled = enabled,
        interactionSource = interactionSource,
        contentPadding = textFieldWithLabelPadding(start = 16.dp, end = 16.dp),
        visualTransformation = VisualTransformation.None,
        colors = colors
      )
    }
  )
}
