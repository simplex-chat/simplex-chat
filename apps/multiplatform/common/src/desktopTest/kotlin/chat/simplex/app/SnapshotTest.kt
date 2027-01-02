package chat.simplex.app

import androidx.compose.foundation.background
import androidx.compose.foundation.layout.Box
import androidx.compose.foundation.layout.width
import androidx.compose.runtime.Composable
import androidx.compose.runtime.CompositionLocalProvider
import androidx.compose.runtime.collectAsState
import androidx.compose.ui.Modifier
import androidx.compose.ui.layout.onSizeChanged
import androidx.compose.ui.platform.LocalDensity
import androidx.compose.ui.unit.DpSize
import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.WindowState
import boofcv.alg.fiducial.qrcode.QrCode
import chat.simplex.common.model.ChatController.appPrefs
import chat.simplex.common.model.ChatLayoutMode
import chat.simplex.common.model.ChatModel
import chat.simplex.common.platform.chatParseMarkdown
import chat.simplex.common.platform.chatSendCmdRetry
import chat.simplex.common.platform.dbAbsolutePrefixPath
import chat.simplex.common.simplexWindowState
import chat.simplex.common.ui.theme.*
import chat.simplex.common.views.PreviewTerminalLayout
import chat.simplex.common.views.badges.PreviewPeriodCards
import chat.simplex.common.views.call.PreviewIncomingCallAlertLayout
import chat.simplex.common.views.chat.*
import chat.simplex.common.views.chat.group.*
import chat.simplex.common.views.chat.item.*
import chat.simplex.common.views.chatlist.*
import chat.simplex.common.views.contacts.PreviewArchivedContactMenu
import chat.simplex.common.views.database.*
import chat.simplex.common.views.helpers.*
import chat.simplex.common.views.newchat.*
import chat.simplex.common.views.onboarding.*
import chat.simplex.common.views.usersettings.*
import chat.simplex.common.views.usersettings.networkAndServers.*
import kotlinx.serialization.Serializable
import kotlinx.serialization.encodeToString
import kotlinx.serialization.json.Json
import org.jetbrains.skia.EncodedImageFormat
import org.jetbrains.skia.Image
import org.jetbrains.skia.Surface
import java.io.File
import java.io.RandomAccessFile
import java.util.Locale
import java.util.TimeZone
import kotlin.math.roundToInt
import kotlin.test.Test
import kotlin.test.assertEquals

private const val SCENE_WIDTH = 402
private const val SCENE_MAX_HEIGHT = 874
private const val PREVIEW_QR_LINK = "https://smp6.simplex.im/a#lrdvu2d8A1GumSmoKb2krQmtKhWXq-tyGpHuM7aMwsw"

private val chatItemFontScales = listOf(1f, 1.4f, 1.5f)

private val databaseBackups = listOf("_chat.db.bak", "_agent.db.bak").map { File(dbAbsolutePrefixPath + it) }

private class SnapshotScene(val name: String, val fontScales: List<Float> = listOf(1f), val roundness: Float = 0.75f, val locale: Locale = Locale.US, val content: @Composable () -> Unit)

@Serializable
private class Snapshot(val scene: String, val theme: String, val fontScale: Float, val file: String, val width: Int, val height: Int)

private val indexJson = Json { prettyPrint = true }

private val previewScenes = listOf(
  SnapshotScene("TerminalView.PreviewTerminalLayout") { PreviewTerminalLayout() },
  SnapshotScene("IncomingCallAlertView.PreviewIncomingCallAlertLayout") { PreviewIncomingCallAlertLayout() },
  SnapshotScene("ChatInfoView.PreviewChatInfoLayout") { chat.simplex.common.views.chat.PreviewChatInfoLayout() },
  SnapshotScene("ChatInfoView.PreviewDeleteContactDialogNotify") { PreviewDeleteContactDialogNotify() },
  SnapshotScene("ChatInfoView.PreviewDeleteContactDialogAsk") { PreviewDeleteContactDialogAsk() },
  SnapshotScene("ChatInfoView.PreviewDeleteContactKeepConversationDialog") { PreviewDeleteContactKeepConversationDialog() },
  SnapshotScene("ChatInfoView.PreviewContactArchivedAlert") { PreviewContactArchivedAlert() },
  SnapshotScene("ChatInfoView.PreviewDeletedContactArchivedAlert") { PreviewDeletedContactArchivedAlert() },
  SnapshotScene("ChatInfoView.PreviewContactDeletedFromArchiveAlert") { PreviewContactDeletedFromArchiveAlert() },
  SnapshotScene("ChatInfoView.PreviewChatInfoLayoutDeleteAndBan") { PreviewChatInfoLayoutDeleteAndBan() },
  SnapshotScene("ChatInfoView.PreviewDeleteAndBanContactDialog") { PreviewDeleteAndBanContactDialog() },
  SnapshotScene("ChatInfoView.PreviewDeleteAndBanKeepConversationDialog") { PreviewDeleteAndBanKeepConversationDialog() },
  SnapshotScene("ChatInfoView.PreviewDeleteAndBanContactForeverDialog") { PreviewDeleteAndBanContactForeverDialog() },
  SnapshotScene("ChatItemInfoView.PreviewChatItemInfoViewHighPriority") { PreviewChatItemInfoViewHighPriority() },
  SnapshotScene("ChatView.PreviewChatLayout") { PreviewChatLayout() },
  SnapshotScene("ChatView.PreviewGroupChatLayout") { PreviewGroupChatLayout() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutTerminal", chatItemFontScales) { PreviewGroupChatLayoutTerminal() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutTerminalMedia", chatItemFontScales) { PreviewGroupChatLayoutTerminalMedia() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutHiddenItems") { PreviewGroupChatLayoutHiddenItems() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutTerminalHiddenItems") { PreviewGroupChatLayoutTerminalHiddenItems() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutTerminalDefects", chatItemFontScales) { PreviewGroupChatLayoutTerminalDefects() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutBanner") { PreviewGroupChatLayoutBanner() },
  SnapshotScene("ChatView.PreviewGroupChatLayoutTerminalSession") { PreviewGroupChatLayoutTerminalSession() },
  SnapshotScene("ChatView.PreviewUnreadScrollButtons") { PreviewUnreadScrollButtons() },
  SnapshotScene("ComposeFileView.PreviewComposeFileView") { PreviewComposeFileView() },
  SnapshotScene("ComposeVoiceView.PreviewComposeAudioView") { PreviewComposeAudioView() },
  SnapshotScene("ContextItemView.PreviewContextItemView") { PreviewContextItemView() },
  SnapshotScene("SendMsgView.PreviewSendMsgView") { PreviewSendMsgView() },
  SnapshotScene("SendMsgView.PreviewSendMsgViewEditing") { PreviewSendMsgViewEditing() },
  SnapshotScene("SendMsgView.PreviewSendMsgViewInProgress") { PreviewSendMsgViewInProgress() },
  SnapshotScene("AddGroupMembersView.PreviewAddGroupMembersLayout") { PreviewAddGroupMembersLayout() },
  SnapshotScene("GroupChatInfoView.PreviewGroupChatInfoLayout") { PreviewGroupChatInfoLayout() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteGroupDialog") { PreviewDeleteGroupDialog() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteGroupKeepConversationDialog") { PreviewDeleteGroupKeepConversationDialog() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteChannelDialog") { PreviewDeleteChannelDialog() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteChannelKeepConversationDialog") { PreviewDeleteChannelKeepConversationDialog() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteBusinessChatDialog") { PreviewDeleteBusinessChatDialog() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteBusinessChatKeepConversationDialog") { PreviewDeleteBusinessChatKeepConversationDialog() },
  SnapshotScene("GroupChatInfoView.PreviewBusinessChatInfoLayout") { PreviewBusinessChatInfoLayout() },
  SnapshotScene("GroupChatInfoView.PreviewDeleteAndBanCustomerDialog") { PreviewDeleteAndBanCustomerDialog() },
  SnapshotScene("GroupChatInfoView.PreviewCantBanCustomerAlert") { PreviewCantBanCustomerAlert() },
  SnapshotScene("GroupChatInfoView.PreviewRemoveMembersPreviousVersion") { PreviewRemoveMembersPreviousVersion() },
  SnapshotScene("GroupChatInfoView.PreviewMemberMenuOwner") { PreviewMemberMenuOwner() },
  SnapshotScene("GroupChatInfoView.PreviewBannedMemberMenuOwner") { PreviewBannedMemberMenuOwner() },
  SnapshotScene("GroupChatInfoView.PreviewMemberMenuMember") { PreviewMemberMenuMember() },
  SnapshotScene("GroupMemberInfoView.PreviewGroupMemberInfoLayout") { PreviewGroupMemberInfoLayout() },
  SnapshotScene("GroupMemberInfoView.PreviewBanMemberDialog") { PreviewBanMemberDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewBanMemberDialogModerator") { PreviewBanMemberDialogModerator() },
  SnapshotScene("GroupMemberInfoView.PreviewBanMembersDialog") { PreviewBanMembersDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewBanMembersDialogPreviousVersion") { PreviewBanMembersDialogPreviousVersion() },
  SnapshotScene("GroupMemberInfoView.PreviewRemoveBannedMemberDialog") { PreviewRemoveBannedMemberDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewRemoveBannedMembersDialog") { PreviewRemoveBannedMembersDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewRemoveForeverDialog") { PreviewRemoveForeverDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewLiftBanAlert") { PreviewLiftBanAlert() },
  SnapshotScene("GroupMemberInfoView.PreviewLiftBanMembersAlert") { PreviewLiftBanMembersAlert() },
  SnapshotScene("GroupMemberInfoView.PreviewHideMessagesAlert") { PreviewHideMessagesAlert() },
  SnapshotScene("GroupMemberInfoView.PreviewShowMessagesAlert") { PreviewShowMessagesAlert() },
  SnapshotScene("GroupMemberInfoView.PreviewBanSubscriberDialog") { PreviewBanSubscriberDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewBanSubscriberDialogModerator") { PreviewBanSubscriberDialogModerator() },
  SnapshotScene("GroupMemberInfoView.PreviewRemoveBannedSubscriberDialog") { PreviewRemoveBannedSubscriberDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewRemoveSubscriberForeverDialog") { PreviewRemoveSubscriberForeverDialog() },
  SnapshotScene("GroupMemberInfoView.PreviewLiftBanSubscriberAlert") { PreviewLiftBanSubscriberAlert() },
  SnapshotScene("GroupMemberInfoView.PreviewPeerTypePlaceholders") { PreviewPeerTypePlaceholders() },
  SnapshotScene("CIEventView.CIEventViewPreview", chatItemFontScales) { CIEventViewPreview() },
  SnapshotScene("CIGroupInvitationView.PendingCIGroupInvitationViewPreview", chatItemFontScales) { PendingCIGroupInvitationViewPreview() },
  SnapshotScene("CIGroupInvitationView.CIGroupInvitationViewAcceptedPreview", chatItemFontScales) { CIGroupInvitationViewAcceptedPreview() },
  SnapshotScene("CIGroupInvitationView.CIGroupInvitationViewLongNamePreview", chatItemFontScales) { CIGroupInvitationViewLongNamePreview() },
  SnapshotScene("CIMetaView.PreviewCIMetaView", chatItemFontScales) { SimpleXTheme { PreviewCIMetaView() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewUnread", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewUnread() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewSendFailed", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewSendFailed() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewSendNoAuth", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewSendNoAuth() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewSendSent", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewSendSent() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewEdited", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewEdited() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewEditedUnread", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewEditedUnread() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewEditedSent", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewEditedSent() } },
  SnapshotScene("CIMetaView.PreviewCIMetaViewDeletedContent", chatItemFontScales) { SimpleXTheme { PreviewCIMetaViewDeletedContent() } },
  SnapshotScene("CIVoiceView.PreviewVoiceMessages", chatItemFontScales) { PreviewVoiceMessages() },
  SnapshotScene("CIVoiceView.PreviewVoiceMessagesFramedAndSmall", chatItemFontScales) { PreviewVoiceMessagesFramedAndSmall() },
  SnapshotScene("CIVoiceView.PreviewFramedVoiceSpeed", chatItemFontScales) { PreviewFramedVoiceSpeed() },
  SnapshotScene("CIVoiceView.PreviewVoiceMessagesTerminal", chatItemFontScales) { PreviewVoiceMessagesTerminal() },
  SnapshotScene("CIVoiceView.PreviewVoiceMessagesTerminalShortTime", chatItemFontScales, locale = Locale("es", "ES")) { PreviewVoiceMessagesTerminalShortTime() },
  SnapshotScene("ChatItemView.PreviewChatItemView", chatItemFontScales) { SimpleXTheme { PreviewChatItemView() } },
  SnapshotScene("ChatItemView.PreviewChatItemViewEmptyLines", chatItemFontScales) { SimpleXTheme { PreviewChatItemViewEmptyLines() } },
  SnapshotScene("ChatItemView.PreviewChatItemViewEmptyLinesTerminal", chatItemFontScales) { SimpleXTheme { PreviewChatItemViewEmptyLinesTerminal() } },
  SnapshotScene("ChatItemView.PreviewChatItemViewHighPriority", chatItemFontScales) { SimpleXTheme { PreviewChatItemViewHighPriority() } },
  SnapshotScene("ChatItemView.PreviewChatItemViewLive", chatItemFontScales) { SimpleXTheme { PreviewChatItemViewLive() } },
  SnapshotScene("ChatItemView.PreviewChatItemViewDeletedContent", chatItemFontScales) { PreviewChatItemViewDeletedContent() },
  SnapshotScene("DeletedItemView.PreviewDeletedItemView", chatItemFontScales) { PreviewDeletedItemView() },
  SnapshotScene("IntegrityErrorItemView.IntegrityErrorItemViewPreview", chatItemFontScales) { IntegrityErrorItemViewPreview() },
  SnapshotScene("MarkedDeletedItemView.PreviewMarkedDeletedItemView", chatItemFontScales) { PreviewMarkedDeletedItemView() },
  SnapshotScene("MarkdownFileView.PreviewMarkdownFileView") { PreviewMarkdownFileView() },
  SnapshotScene("ChatHelpView.PreviewChatHelpLayout") { PreviewChatHelpLayout() },
  SnapshotScene("ChatListNavLinkView.PreviewChatListNavLinkDirect") { PreviewChatListNavLinkDirect() },
  SnapshotScene("ChatListNavLinkView.PreviewChatListNavLinkGroup") { PreviewChatListNavLinkGroup() },
  SnapshotScene("ChatListNavLinkView.PreviewChatListNavLinkContactRequest") { PreviewChatListNavLinkContactRequest() },
  SnapshotScene("ChatListNavLinkView.PreviewContactMenu") { PreviewContactMenu() },
  SnapshotScene("ChatListNavLinkView.PreviewGroupMenu") { PreviewGroupMenu() },
  SnapshotScene("ChatListNavLinkView.PreviewBusinessChatMenu") { PreviewBusinessChatMenu() },
  SnapshotScene("ContactListNavView.PreviewArchivedContactMenu") { PreviewArchivedContactMenu() },
  SnapshotScene("ChatListView.PreviewTagsView") { PreviewTagsView() },
  SnapshotScene("ChatPreviewView.PreviewChatPreviewView") { PreviewChatPreviewView() },
  SnapshotScene("ChatPreviewView.PreviewChatPreviewViewPriority") { PreviewChatPreviewViewPriority() },
  SnapshotScene("TagListView.PreviewTagListView") { PreviewTagListView() },
  SnapshotScene("DatabaseEncryptionView.PreviewDatabaseEncryptionLayout") { PreviewDatabaseEncryptionLayout() },
  SnapshotScene("DatabaseErrorView.PreviewChatInfoLayout") { chat.simplex.common.views.database.PreviewChatInfoLayout() },
  SnapshotScene("DatabaseView.PreviewDatabaseLayout") { PreviewDatabaseLayout() },
  SnapshotScene("DatabaseView.PreviewDatabaseManagementView") { PreviewDatabaseManagementView() },
  SnapshotScene("ChatInfoImage.PreviewChatInfoImage") { PreviewChatInfoImage() },
  SnapshotScene("LinkPreviews.PreviewChatItemLinkView") { PreviewChatItemLinkView() },
  SnapshotScene("LinkPreviews.PreviewComposeLinkView") { PreviewComposeLinkView() },
  SnapshotScene("LinkPreviews.PreviewComposeLinkViewLoading") { PreviewComposeLinkViewLoading() },
  SnapshotScene("SimpleButton.PreviewShareButton") { PreviewShareButton() },
  SnapshotScene("ConnectPlan.PreviewLinkNoticeAlertGroup") { PreviewLinkNoticeAlertGroup() },
  SnapshotScene("ConnectPlan.PreviewLinkNoticeAlertContact") { PreviewLinkNoticeAlertContact() },
  SnapshotScene("ContactConnectionInfoView.PreviewContactConnectionInfoView") { PreviewContactConnectionInfoView() },
  SnapshotScene("NewChatSheet.PreviewNewChatSheet") { PreviewNewChatSheet() },
  SnapshotScene("QRCode.PreviewQRCode") { PreviewQRCode() },
  SnapshotScene("HowItWorks.PreviewHowItWorks") { PreviewHowItWorks() },
  SnapshotScene("SimpleXInfo.PreviewSimpleXInfo") { PreviewSimpleXInfo() },
  SnapshotScene("WhatsNewView.PreviewWhatsNewView") { PreviewWhatsNewView() },
  SnapshotScene("WhatsNewView.PreviewWhatsNewViewNamesOpen") { PreviewWhatsNewViewNamesOpen() },
  SnapshotScene("SetNotificationsMode.PreviewSetNotificationsMode") { PreviewSetNotificationsMode() },
  SnapshotScene("BadgesHowLongView.PreviewPeriodCards") { PreviewPeriodCards() },
  SnapshotScene("HelpView.PreviewHelpView") { PreviewHelpView() },
  SnapshotScene("MarkdownHelpView.PreviewMarkdownHelpView") { PreviewMarkdownHelpView() },
  SnapshotScene("SettingsView.PreviewSettingsLayout") { PreviewSettingsLayout() },
  SnapshotScene("PrivacySettings.PreviewPrivacySettingsView") { PreviewPrivacySettingsView() },
  SnapshotScene("UserAddressView.PreviewUserAddressLayoutNoAddress") { PreviewUserAddressLayoutNoAddress() },
  SnapshotScene("UserAddressView.PreviewUserAddressLayoutAddressCreated") { PreviewUserAddressLayoutAddressCreated() },
  SnapshotScene("SetSimplexNameView.PreviewSetSimplexDomainView") { PreviewSetSimplexDomainView() },
  SnapshotScene("SetSimplexNameView.PreviewSetSimplexDomainViewNoName") { PreviewSetSimplexDomainViewNoName() },
  SnapshotScene("AdvancedNetworkSettings.PreviewAdvancedNetworkSettingsLayout") { PreviewAdvancedNetworkSettingsLayout() },
  SnapshotScene("NetworkAndServers.PreviewNetworkAndServersLayout") { PreviewNetworkAndServersLayout() },
  SnapshotScene("AppUpdater.PreviewUpdateChannelSettingsOfGitHubInstalls") { PreviewUpdateChannelSettingsOfGitHubInstalls() },
  SnapshotScene("AppUpdater.PreviewUpdateChannelSettingsOfStoreInstalls") { PreviewUpdateChannelSettingsOfStoreInstalls() },
  SnapshotScene("AppUpdater.PreviewUpdateChannelChoicesOfGitHubInstalls") { PreviewUpdateChannelChoicesOfGitHubInstalls() },
  SnapshotScene("AppUpdater.PreviewUpdateChannelChoicesOfStoreInstalls") { PreviewUpdateChannelChoicesOfStoreInstalls() },
  SnapshotScene("AppUpdater.PreviewReinstallAlert") { PreviewReinstallAlert() },
  SnapshotScene("AppUpdater.PreviewReinstallAlertForStable") { PreviewReinstallAlertForStable() },
  SnapshotScene("AppUpdater.PreviewReinstallAlertForBeta") { PreviewReinstallAlertForBeta() },
  SnapshotScene("AppUpdater.PreviewUpdateAlertOfApkInstall") { PreviewUpdateAlertOfApkInstall() },
  SnapshotScene("AppUpdater.PreviewUpdateAlertOfReleaseApkInstall") { PreviewUpdateAlertOfReleaseApkInstall() },
  SnapshotScene("AppUpdater.PreviewUpdateAlertOfPlaySharingInstall") { PreviewUpdateAlertOfPlaySharingInstall() },
  SnapshotScene("AppUpdater.PreviewUpdateAlertOfPlayStoreInstall") { PreviewUpdateAlertOfPlayStoreInstall() },
  SnapshotScene("AppUpdater.PreviewUpdateAlertOfFDroidInstall") { PreviewUpdateAlertOfFDroidInstall() },
)

private val avatarScenes = listOf(
  SnapshotScene("Avatars.ChatListPeople", chatItemFontScales) { AvatarChatListPeople() },
  SnapshotScene("Avatars.ChatListGroups", chatItemFontScales) { AvatarChatListGroups() },
  SnapshotScene("Avatars.Toolbars", chatItemFontScales) { AvatarToolbars() },
  SnapshotScene("Avatars.Rows") { AvatarRows() },
  SnapshotScene("Avatars.LinksAndBadge") { AvatarLinksAndBadge() },
  SnapshotScene("Avatars.Lists") { AvatarLists() },
  SnapshotScene("Avatars.ChannelMembers") { AvatarChannelMembers() },
)

private val roundnessScenes = listOf(
  SnapshotScene("Roundness.TerminalDefects", roundness = 0.3f) { PreviewGroupChatLayoutTerminalDefects() },
)

private val chainAddressScenes = listOf(
  SnapshotScene("ChainAddresses.Messages", chatItemFontScales) { ChainAddressMessages() },
  SnapshotScene("ChainAddresses.MessagesTerminal", chatItemFontScales) { CompositionLocalProvider(LocalChatLayout provides ChatLayoutMode.Terminal) { ChainAddressMessages() } },
  SnapshotScene("ChainAddresses.OpenInWalletAlert") { OpenInWalletAlertPreview() },
  SnapshotScene("ChainAddresses.NoWalletAlert") { NoWalletAlertPreview() },
  SnapshotScene("ChainAddresses.AddressSigningNotice") { AddressSigningNoticePreview() },
)

private val linkScenes = listOf(
  SnapshotScene("OpenLink.WebLinkAlert") { OpenWebLinkAlertPreview() },
  SnapshotScene("OpenLink.CleanWebLinkAlert") { OpenCleanWebLinkAlertPreview() },
)

private val commandScenes = listOf(
  SnapshotScene("Commands.EditFlag", chatItemFontScales) { EditCommandMessage() },
  SnapshotScene("Commands.EditFlagChat") { EditCommandChatEmpty() },
  SnapshotScene("Commands.EditFlagChatEdited") { EditCommandChatEdited() },
  SnapshotScene("Commands.EditFlagChatReply") { EditCommandChatReply() },
)

private val previewsCallingCore = listOf(
  "AddChannelView.PreviewAddChannelView",
  "AddGroupView.PreviewAddGroupLayout",
  "GroupProfileView.PreviewGroupProfileLayout",
  "UserProfileView.PreviewUserProfileLayoutEditOff",
  "UserProfileView.PreviewUserProfileLayoutEditOn",
)

private val previewFunction = Regex("""@Preview\s+(?:@Composable\s+)?(?:\w+\s+)*fun\s+(\w+)""")

class SnapshotTest {
  @Test
  fun everyPreviewIsRendered() {
    assertEquals(previewsInSources(), (previewScenes.map { it.name } + previewsCallingCore).sorted())
  }

  @Test
  fun renderPreviews() {
    val dir = File(System.getenv("SNAPSHOT_DIR") ?: "build/snapshots").apply { mkdirs() }
    val locale = Locale.getDefault()
    val timeZone = TimeZone.getDefault()
    val theme = appPrefs.currentTheme.get()!!
    val themeOverrides = appPrefs.themeOverrides.get()
    val fontScale = appPrefs.fontScale.get()
    val densityScale = appPrefs.densityScale.get()
    val oneHandUI = appPrefs.oneHandUI.get()
    val chatBottomBar = appPrefs.chatBottomBar.get()
    val chatItemRoundness = appPrefs.chatItemRoundness.get()
    val chatItemTail = appPrefs.chatItemTail.get()
    val privacyMediaBlurRadius = appPrefs.privacyMediaBlurRadius.get()
    val appearanceBarsBlurRadius = appPrefs.appearanceBarsBlurRadius.get()
    val inAppBarsAlpha = appPrefs.inAppBarsAlpha.get()
    val appBarMaxHeightPx = AppBarHandler.appBarMaxHeightPx
    val parseMarkdown = chatParseMarkdown
    val sendCmd = chatSendCmdRetry
    val index = mutableListOf<Snapshot>()
    val failures = mutableListOf<String>()
    try {
      chatParseMarkdown = { "{}" }
      chatSendCmdRetry = { _, _, _ -> "{}" }
      Locale.setDefault(Locale.US)
      TimeZone.setDefault(TimeZone.getTimeZone("UTC"))
      simplexWindowState.windowState = WindowState(size = DpSize(SCENE_WIDTH.dp, SCENE_MAX_HEIGHT.dp))
      appPrefs.densityScale.set(1f)
      appPrefs.oneHandUI.set(true)
      appPrefs.chatBottomBar.set(true)
      appPrefs.chatItemTail.set(true)
      appPrefs.privacyMediaBlurRadius.set(0)
      appPrefs.appearanceBarsBlurRadius.set(if (appPrefs.deviceSupportsBlur) 50 else 0)
      appPrefs.inAppBarsAlpha.set(appPrefs.inAppBarsDefaultAlpha)
      appPrefs.themeOverrides.set(listOf(ThemeOverrides(base = DefaultTheme.LIGHT), ThemeOverrides(base = DefaultTheme.DARK)))
      File(dbAbsolutePrefixPath).parentFile.mkdirs()
      for (backup in databaseBackups) {
        RandomAccessFile(backup, "rw").use { it.setLength(775_616_512) }
        backup.setLastModified(previewDate.toEpochMilliseconds())
      }
      for (base in listOf(DefaultTheme.LIGHT, DefaultTheme.DARK)) {
        ThemeManager.applyTheme(base.themeName)
        val themeName = base.name.lowercase()
        for (scene in previewScenes + avatarScenes + roundnessScenes + chainAddressScenes + linkScenes + commandScenes) {
          appPrefs.chatItemRoundness.set(scene.roundness)
          Locale.setDefault(scene.locale)
          for (scale in scene.fontScales) {
            appPrefs.fontScale.set(scale)
            ChatModel.terminalItems.value = listOf()
            val file = "${scene.name}-$themeName-font-${(scale * 100).roundToInt()}.png"
            try {
              val image = renderSnapshot(scene.content)
              File(dir, file).writeBytes(image.encodeToData(EncodedImageFormat.PNG)!!.bytes)
              index += Snapshot(scene.name, themeName, scale, file, image.width, image.height)
            } catch (e: Throwable) {
              failures += "$file: ${e.stackTraceToString()}"
            }
          }
        }
      }
      File(dir, "index-desktop.json").writeText(indexJson.encodeToString(index))
    } finally {
      Locale.setDefault(locale)
      TimeZone.setDefault(timeZone)
      appPrefs.themeOverrides.set(themeOverrides)
      appPrefs.fontScale.set(fontScale)
      appPrefs.densityScale.set(densityScale)
      appPrefs.oneHandUI.set(oneHandUI)
      appPrefs.chatBottomBar.set(chatBottomBar)
      appPrefs.chatItemRoundness.set(chatItemRoundness)
      appPrefs.chatItemTail.set(chatItemTail)
      appPrefs.privacyMediaBlurRadius.set(privacyMediaBlurRadius)
      appPrefs.appearanceBarsBlurRadius.set(appearanceBarsBlurRadius)
      appPrefs.inAppBarsAlpha.set(inAppBarsAlpha)
      AppBarHandler.appBarMaxHeightPx = appBarMaxHeightPx
      ThemeManager.applyTheme(theme)
      chatParseMarkdown = parseMarkdown
      chatSendCmdRetry = sendCmd
      databaseBackups.forEach { it.delete() }
    }
    assertEquals(emptyList(), failures)
  }
}

private fun renderSnapshot(content: @Composable () -> Unit): Image {
  var height = 0
  val fixedQRCode = qrCodeBitmap(PREVIEW_QR_LINK, 1024, QrCode.ErrorLevel.M)
  val frame = renderScene(width = SCENE_WIDTH, height = SCENE_MAX_HEIGHT, frames = 4) {
    AppBarHandler.appBarMaxHeightPx = with(LocalDensity.current) { AppBarHeight.roundToPx() }
    Box(Modifier.width(SCENE_WIDTH.dp).background(CurrentColors.collectAsState().value.colors.background).onSizeChanged { height = it.height }) {
      CompositionLocalProvider(LocalAppBarHandler provides rememberAppBarHandler(), LocalFixedQRCode provides fixedQRCode, content = content)
    }
  }
  return Surface.makeRasterN32Premul(SCENE_WIDTH, height).run {
    canvas.drawImage(frame, 0f, 0f)
    makeImageSnapshot()
  }
}

private fun previewsInSources(): List<String> =
  listOf("src/commonMain/kotlin", "src/desktopMain/kotlin")
    .flatMap { dir -> File(dir).walk().filter { it.extension == "kt" } }
    .flatMap { file -> previewFunction.findAll(withoutComments(file.readText())).map { "${file.nameWithoutExtension}.${it.groupValues[1]}" } }
    .sorted()

private fun withoutComments(source: String): String {
  val code = StringBuilder()
  var i = 0
  while (i < source.length) {
    val end = tokenEnd(source, i)
    if (source.startsWith("//", i) || source.startsWith("/*", i)) code.append(' ') else code.append(source, i, end)
    i = end
  }
  return code.toString()
}

private fun tokenEnd(source: String, start: Int): Int = when {
  source.startsWith("//", start) -> source.indexOf('\n', start).takeIf { it >= 0 } ?: source.length
  source.startsWith("/*", start) -> {
    var depth = 0
    var i = start
    do {
      when {
        source.startsWith("/*", i) -> { depth++; i += 2 }
        source.startsWith("*/", i) -> { depth--; i += 2 }
        else -> i++
      }
    } while (depth > 0)
    i
  }
  source.startsWith("\"\"\"", start) -> {
    var i = source.indexOf("\"\"\"", start + 3)
    while (source.startsWith("\"\"\"\"", i)) i++
    i + 3
  }
  source[start] == '"' || source[start] == '\'' -> {
    var i = start + 1
    while (source[i] != source[start]) i += if (source[i] == '\\') 2 else 1
    i + 1
  }
  else -> start + 1
}
