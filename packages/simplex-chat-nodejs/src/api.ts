import {CC, CEvt, CR, ChatEvent, ChatResponse, T} from "@simplex-chat/types"
import * as core from "./core"
import * as util from "./util"

export class ChatCommandError extends Error {
  constructor(public message: string, public response: ChatResponse) {
    super(message)
  }
}

/**
 * Connection request types.
 * @enum {string}
 */
export enum ConnReqType {
  Invitation = "invitation",
  Contact = "contact",
}

/**
 * Bot address settings.
 */
export interface BotAddressSettings {
  /**
   * Automatically accept contact requests.
   * @default true
   */
  autoAccept?: boolean

  /**
   * Optional welcome message to show before connection to the users.
   * @default undefined (no welcome message)
   */
  welcomeMessage?: T.MsgContent | string | undefined

  /**
   * Business contact address.
   * For all requests business chats will be created where other participants can be added.
   * @default false
   */
  businessAddress?: boolean

  chatLayout?: T.ChatLayout
}

export const defaultBotAddressSettings: BotAddressSettings = {
  autoAccept: true,
  welcomeMessage: undefined,
  businessAddress: false,
  chatLayout: undefined
}

export type EventSubscriberFunc<K extends CEvt.Tag> = (event: ChatEvent & {type: K}, chat: ChatApi) => void | Promise<void>

export type EventSubscribers = {[K in CEvt.Tag]?: EventSubscriberFunc<K>}

interface EventSubscriber<K extends CEvt.Tag> {
  subscriber: EventSubscriberFunc<K>
  once: boolean
}

/**
 * Database configuration. `type` selects the libsimplex backend loaded by
 * `ChatApi.init`; one backend per process.
 */
export type DbConfig =
  | {
      /** SQLite backend (default). */
      type: "sqlite"
      /** File prefix — two schema files are named `<prefix>_chat.db` and `<prefix>_agent.db`. */
      filePrefix: string
      /** Optional SQLCipher encryption key. Empty/omitted = unencrypted. */
      encryptionKey?: string
    }
  | {
      /** PostgreSQL backend (Linux x86_64 only, libpq5 required). */
      type: "postgres"
      /** Schema prefix used to namespace tables. Defaults to `"simplex_v1"` when omitted. */
      schemaPrefix?: string
      /** PostgreSQL connection string (e.g. `postgres://user:pass@host/db`). */
      connectionString: string
    }

function chatErrorEvent(err: unknown): ChatEvent {
  if (err instanceof core.ChatAPIError && err.chatError) return {type: "chatError", chatError: err.chatError}
  throw err
}

function dbConfigToMigrateArgs(db: DbConfig): [string, string] {
  switch (db.type) {
    case "sqlite":
      return [db.filePrefix, db.encryptionKey ?? ""]
    case "postgres":
      return [db.schemaPrefix ?? "", db.connectionString]
    default:
      throw new Error(`Invalid DbConfig: ${JSON.stringify(db satisfies never)}`)
  }
}

/**
 * Main API class for interacting with the chat core library.
 */
export class ChatApi {
  private receiveEvents = false
  private eventsLoop: Promise<void> | undefined = undefined
  private subscribers: {[K in CEvt.Tag]?: EventSubscriber<K>[]} = {}
  private receivers: EventSubscriberFunc<CEvt.Tag>[] = []

  private constructor(protected ctrl_: bigint | undefined) {}

  /**
   * Initializes the ChatApi, loading libsimplex for `db.type` (downloaded on first use).
   * @param {DbConfig} db - Database configuration (sqlite or postgres).
   * @param {core.MigrationConfirmation} [confirm=core.MigrationConfirmation.YesUp] - Migration confirmation mode.
   * @param {number} [queueSize] - Size of internal queues, the core default is used when omitted.
   */
  static async init(
    db: DbConfig,
    confirm = core.MigrationConfirmation.YesUp,
    queueSize?: number
  ): Promise<ChatApi> {
    const [path, key] = dbConfigToMigrateArgs(db)
    await core.loadLibrary(db.type)
    const ctrl = await core.chatMigrateInit(path, key, confirm, queueSize)
    return new ChatApi(ctrl)
  }

  /**
   * Start chat controller. Must be called with the existing user profile.
   */
  async startChat(): Promise<void> {
    if (this.eventsLoop) throw new Error("chat already started")
    const ctrl = this.ctrl
    this.receiveEvents = true
    this.eventsLoop = this.runEventsLoop()
    let r: ChatResponse
    try {
      r = await core.chatSendCmd(ctrl, CC.StartChat.cmdString({mainApp: true, enableSndFiles: true, serviceRequests: false}))
    } catch (e) {
      await this.stopEventsLoop()
      throw e
    }
    if (r.type !== "chatStarted" && r.type !== "chatRunning") {
      await this.stopEventsLoop()
      throw new ChatCommandError("error starting chat", r)
    }
  }

  /**
   * Stop chat controller.
   * `close` calls it before closing the database.
   * Usually doesn't need to be called in chat bots.
   */
  async stopChat(): Promise<void> {
    const r = await this.sendChatCmd(CC.APIStopChat.cmdString({}))
    if (r.type !== "chatStopped") throw new ChatCommandError("error stopping chat", r)
    await this.stopEventsLoop()
  }

  /**
   * Stop chat controller and close chat database.
   * The database is not closed if stopping fails.
   * Usually doesn't need to be called in chat bots.
   */
  async close(): Promise<void> {
    // a running controller keeps using the database connections that closing frees
    await this.stopChat()
    await core.chatCloseStore(this.ctrl)
    this.ctrl_ = undefined
  }

  private async stopEventsLoop(): Promise<void> {
    this.receiveEvents = false
    if (this.eventsLoop) await this.eventsLoop
    this.eventsLoop = undefined
  }

  private async runEventsLoop(): Promise<void> {
    while (this.receiveEvents) {
      try {
        const event = await this.recvChatEvent().catch(chatErrorEvent)
        if (!event) continue
        const subs = this.subscribers[event.type]
        if (subs) {
          for (const {subscriber, once} of [...subs]) {
            try {
              const p = (subscriber as EventSubscriberFunc<typeof event.type>)(event, this)
              if (p instanceof Promise) await p
            } catch(e) {
              console.log(`${event.type} event processing error`, e)
            }
            if (once) this.off(event.type, subscriber as EventSubscriberFunc<typeof event.type>)
          }
        }
        for (const r of [...this.receivers]) {          
          try {
            const p = r(event, this)
            if (p instanceof Promise) await p
          } catch(e) {
            console.log(`${event.type} event processing error`, e)
          }
        }
      } catch(err) {
        console.log("Invalid event", err)
      }
    }
  }
  
  /**
   * Subscribe multiple event handlers at once.
   * @param subscribers - An object mapping event types (CEvt.Tag) to their subscriber functions.
   * @throws {Error} If the same function is subscribed to event.
   */
  on<K extends CEvt.Tag>(subscribers: EventSubscribers): void
  
  /**
   * Subscribe a handler to a specific event.
   * @param {CEvt.Tag} event - The event type to subscribe to.
   * @param subscriber - The subscriber function for the event.
   * @throws {Error} If the same function is subscribed to event.
   */
  on<K extends CEvt.Tag>(event: K, subscriber: EventSubscriberFunc<K>): void
  on<K extends CEvt.Tag>(events: K | EventSubscribers, subscriber?: EventSubscriberFunc<K>): void {
    if (typeof events === "string" && subscriber) {
      this.on_(events, subscriber)
    } else {
      const eventEntries = Object.entries(events) as [CEvt.Tag, EventSubscriberFunc<CEvt.Tag> | undefined][]
      for (const [event, subscriber] of eventEntries) {
        if (subscriber) this.on_(event, subscriber)
      }      
    }
  }
  
  private on_<K extends CEvt.Tag>(event: K, subscriber: EventSubscriberFunc<K>, once: boolean = false): void {
    const subs: EventSubscriber<K>[] = this.subscribers[event] || (this.subscribers[event] = [])
    if (subs.some(s => s.subscriber === subscriber)) throw Error(`this function is already subscribed to ${event}`)
    subs.push({subscriber, once})
  }
  
  /**
   * Subscribe a handler to any event.
   * @param receiver - The receiver function for any event.
   * @throws {Error} If the same function is subscribed to event.
   */
  onAny(receiver: EventSubscriberFunc<CEvt.Tag>): void {
    if (this.receivers.some(s => s === receiver)) throw Error("this function is already subscribed")
    this.receivers.push(receiver)
  }
  
  /**
   * Subscribe a handler to a specific event to be delivered one time.
   * @param {CEvt.Tag} event - The event type to subscribe to.
   * @param subscriber - The subscriber function for the event.
   * @throws {Error} If the same function is subscribed to event.
   */
  once<K extends CEvt.Tag>(event: K, subscriber: EventSubscriberFunc<K>): void {
    this.on_(event, subscriber, true)
  }

  /**
   * Waits for specific event, with an optional predicate.
   * Returns `undefined` on timeout if specified.
   */
  wait<K extends CEvt.Tag>(event: K): Promise<ChatEvent & {type: K}>
  wait<K extends CEvt.Tag>(event: K, predicate: ((event: ChatEvent & {type: K}) => boolean) | undefined): Promise<ChatEvent & {type: K}>
  wait<K extends CEvt.Tag>(event: K, timeout: number): Promise<ChatEvent & {type: K} | undefined>
  wait<K extends CEvt.Tag>(event: K, predicate: ((event: ChatEvent & {type: K}) => boolean) | undefined, timeout: number): Promise<ChatEvent & {type: K} | undefined>
  wait<K extends CEvt.Tag>(
    event: K,
    predicate: ((event: ChatEvent & {type: K}) => boolean) | undefined | number = undefined, // number for timeout
    timeout: number = 0 // milliseconds, default - indefinite
  ): Promise<ChatEvent & {type: K} | undefined> {
    if (typeof predicate === "number") {
      timeout = predicate
      predicate = undefined
    }
    return new Promise((resolve, reject) => {
      let done = false
      let timer: NodeJS.Timeout | undefined = undefined
      const cleanup = () => {
        done = true
        clearTimeout(timer)
        this.off(event, subscriber)
      }
      const subscriber: EventSubscriberFunc<K> = async (evt: ChatEvent & {type: K}) => {
        if (done) return
        if (predicate) {
          try { if (!predicate(evt)) return }
          catch(e) { cleanup(); reject(e); return }
        }
        cleanup()
        resolve(evt)
      }
      this.on(event, subscriber)
      if (timeout > 0) {
        timer = setTimeout(() => { if (!done) { cleanup(); resolve(undefined) } }, timeout)
      }
    })
  }

  /**
   * Unsubscribe all or a specific handler from a specific event.
   * @param {CEvt.Tag} event - The event type to unsubscribe from.
   * @param subscriber - An optional subscriber function for the event.
   */    
  off<K extends CEvt.Tag>(event: K, subscriber: EventSubscriberFunc<K> | undefined = undefined): void {
    if (subscriber) {
      const subs = this.subscribers[event]
      if (subs) {
        const i = subs.findIndex(s => s.subscriber === subscriber)
        if (i >= 0) subs.splice(i, 1)
      }
    } else {
      delete this.subscribers[event]
    }
  }

  /**
   * Unsubscribe all or a specific handler from any events.
   * @param receiver - An optional subscriber function for the event.
   */    
  offAny(receiver: EventSubscriberFunc<CEvt.Tag> | undefined = undefined): void {
    if (receiver) {
      const i = this.receivers.findIndex(r => r === receiver)
      if (i >= 0) this.receivers.splice(i, 1)
    } else {
      this.receivers = []
    }
  }
  
  /**
   * Chat controller is initialized
   */
  get initialized(): boolean {
    return typeof this.ctrl_ === "bigint"
  }

  /**
   * Chat controller is started
   */
  get started(): boolean {
    return this.receiveEvents && this.eventsLoop !== undefined 
  }

  /**
   * Chat controller reference
   */
  get ctrl(): bigint {
    if (typeof this.ctrl_ === "bigint") return this.ctrl_
    else throw Error("chat api controller not initialized")
  }
  
  async sendChatCmd(cmd: string): Promise<ChatResponse> {
    return await core.chatSendCmd(this.ctrl, cmd)
  }
  
  async recvChatEvent(wait: number = 500_000): Promise<ChatEvent | undefined> {
    return await core.chatRecvMsgWait(this.ctrl, wait)
  }
  
  /**
   * Create bot address.
   * Network usage: interactive.
   */
  async apiCreateUserAddress(userId: number): Promise<T.CreatedConnLink> {
    const r = await this.sendChatCmd(CC.APICreateMyAddress.cmdString({userId}))
    if (r.type === "userContactLinkCreated") return r.connLinkContact
    throw new ChatCommandError("error creating user address", r)
  }

  /**
   * Deletes a user address.
   * Network usage: background.
   */
  async apiDeleteUserAddress(userId: number): Promise<void> {
    const r = await this.sendChatCmd(CC.APIDeleteMyAddress.cmdString({userId}))
    if (r.type === "userContactLinkDeleted") return
    throw new ChatCommandError("error deleting user address", r)
  }

  /**
   * Get bot address and settings.
   * Network usage: no.
   */
  async apiGetUserAddress(userId: number): Promise<T.UserContactLink | undefined> {
    try {
      const r = await this.sendChatCmd(CC.APIShowMyAddress.cmdString({userId}))
      switch (r.type) {
        case "userContactLink": return r.contactLink
        default: throw new ChatCommandError("error loading user address", r)
      }
    } catch (err) {
      const e = err as any
      if (e.chatError?.type === "errorStore" && e.chatError.storeError?.type === "userContactLinkNotFound") return undefined
      throw e
    }
  }

  /**
   * Add address to bot profile.
   * Network usage: interactive.
   */
  async apiSetProfileAddress(userId: number, enable: boolean): Promise<T.UserProfileUpdateSummary> {
    const r = await this.sendChatCmd(CC.APISetProfileAddress.cmdString({userId, enable}))
    switch (r.type) {
      case "userProfileUpdated":
        return r.updateSummary
      case "userProfileNoChange":
        return {updateSuccesses: 0, updateFailures: 0, changedContacts: []}
      default:
        throw new ChatCommandError("error setting profile address", r)
    }
  }

  /**
   * Set bot address settings.
   * Network usage: interactive.
   */
  async apiSetAddressSettings(userId: number, {autoAccept, welcomeMessage, businessAddress, chatLayout}: BotAddressSettings): Promise<void> {
    const autoReply = welcomeMessage || defaultBotAddressSettings.welcomeMessage
    const settings: T.AddressSettings = {
      autoAccept: (autoAccept === undefined ? defaultBotAddressSettings.autoAccept : autoAccept) ? {acceptIncognito: false} : undefined,
      autoReply: typeof autoReply === "string" ? {type: "text", text: autoReply} : autoReply,
      businessAddress: businessAddress || defaultBotAddressSettings.businessAddress || false,
      chatLayout
    }
    const r = await this.sendChatCmd(CC.APISetAddressSettings.cmdString({userId, settings}))
    if (r.type !== "userContactLinkUpdated") {
      throw new ChatCommandError("error changing user contact address settings", r)
    }
  }

  async apiSetUserDomain(userId: number, simplexDomain?: string): Promise<T.User> {
    const r = await this.sendChatCmd(CC.APISetUserDomain.cmdString({userId, simplexDomain}))
    switch (r.type) {
      case "userProfileUpdated":
      case "userProfileNoChange":
        return r.user
      default:
        throw new ChatCommandError("error setting SimpleX name", r)
    }
  }

  /**
   * Send messages.
   * Network usage: background.
   */
  async apiSendMessages(chat: [T.ChatType, number] | T.ChatRef | T.ChatInfo, messages: T.ComposedMessage[], liveMessage = false): Promise<T.AChatItem[]> {
    const sendRef = Array.isArray(chat)
                    ? {chatType: chat[0], chatId: chat[1]}
                    : "chatType" in chat
                    ? chat
                    : util.chatInfoRef(chat)
    if (!sendRef) throw Error("apiSendMessages: can't send messages to this chat")
    const r = await this.sendChatCmd(
      CC.APISendMessages.cmdString({
        sendRef,
        composedMessages: messages,
        liveMessage,
        signMessages: false
      })
    )
    if (r.type === "newChatItems") return r.chatItems
    throw new ChatCommandError("unexpected response", r)
  }

  /**
   * Send text message.
   * `priority`: -1 silent, 0 normal, 1 high (groups only, for roles allowed by the group preference).
   * Network usage: background.
   */
  async apiSendTextMessage(chat: [T.ChatType, number] | T.ChatRef | T.ChatInfo, text: string, inReplyTo?: number, priority?: number): Promise<T.AChatItem[]> {
    return this.apiSendMessages(chat, [{msgContent: {type: "text", text}, mentions: {}, quotedItemId: inReplyTo, priority}])
  }

  /**
   * Send text message in reply to received message.
   * `priority`: -1 silent, 0 normal, 1 high (groups only, for roles allowed by the group preference).
   * Network usage: background.
   */
  async apiSendTextReply(chatItem: T.AChatItem, text: string, priority?: number): Promise<T.AChatItem[]> {
    return this.apiSendTextMessage(chatItem.chatInfo, text, chatItem.chatItem.meta.itemId, priority)
  }

  /**
   * Update message.
   * A live message stays live with `liveMessage = true` and is finalized with `liveMessage = false`.
   * `priority`: the priority of the updated message, -1 silent, 0 or omitted normal, 1 high (groups only, for roles allowed by the group preference); `asNew = true` makes it new in a group: last, unread and notified by `priority`.
   * Network usage: background.
   */
  async apiUpdateChatItem(chatType: T.ChatType, chatId: number, chatItemId: number, msgContent: T.MsgContent, liveMessage = false, priority?: number, asNew = false): Promise<T.ChatItem> {
    const r = await this.sendChatCmd(
      CC.APIUpdateChatItem.cmdString({
        chatRef: {chatType, chatId},
        chatItemId,
        liveMessage,
        asNew,
        updatedMessage: {msgContent, mentions: {}, priority},
      })
    )
    if (r.type === "chatItemUpdated" || r.type === "chatItemNotChanged") return r.chatItem.chatItem
    throw new ChatCommandError("error updating chat item", r)
  }

  /**
   * Delete message.
   * Network usage: background.
   */
  async apiDeleteChatItems(
    chatType: T.ChatType,
    chatId: number,
    chatItemIds: number[],
    deleteMode: T.CIDeleteMode
  ): Promise<T.ChatItemDeletion[]> {
    const r = await this.sendChatCmd(CC.APIDeleteChatItem.cmdString({chatRef: {chatType, chatId}, chatItemIds, deleteMode}))
    if (r.type === "chatItemsDeleted") return r.chatItemDeletions
    throw new ChatCommandError("error deleting chat item", r)
  }

  /**
   * Moderate message. Requires Moderator role (and higher than message author's).
   * Network usage: background.
   */
  async apiDeleteMemberChatItem(groupId: number, chatItemIds: number[]): Promise<T.ChatItemDeletion[]> {
    const r = await this.sendChatCmd(CC.APIDeleteMemberChatItem.cmdString({groupId, chatItemIds}))
    if (r.type === "chatItemsDeleted") return r.chatItemDeletions
    throw new ChatCommandError("error deleting member chat item", r)  
  }

  /**
   * Add/remove message reaction.
   * Network usage: background.
   */
  async apiChatItemReaction(
    chatType: T.ChatType,
    chatId: number,
    chatItemId: number,
    add: boolean,
    reaction: T.MsgReaction
  ): Promise<T.ACIReaction> {
    const r = await this.sendChatCmd(CC.APIChatItemReaction.cmdString({chatRef: {chatType, chatId}, chatItemId, add, reaction}))
    if (r.type === "chatItemReaction") return r.reaction
    throw new ChatCommandError("error setting item reaction", r)
  }

  /**
   * Receive file.
   * With `approvedRelays = false`, a file on unknown XFTP relays is received only when the IP address is protected; otherwise `fileNotApproved` is thrown.
   * Network usage: no.
   */
  async apiReceiveFile(fileId: number, filePath?: string, approvedRelays = true): Promise<T.AChatItem> {
    const r = await this.sendChatCmd(CC.ReceiveFile.cmdString({fileId, userApprovedRelays: approvedRelays, filePath}))
    if (r.type === "rcvFileAccepted") return r.chatItem
    if (r.type === "rcvFileAcceptedSndCancelled") throw new ChatCommandError("file cancelled by sender", r)
    throw new ChatCommandError("error receiving file", r)
  }

  /**
   * Cancel file.
   * Network usage: background.
   */
  async apiCancelFile(fileId: number): Promise<void> {
    const r = await this.sendChatCmd(CC.CancelFile.cmdString({fileId}))
    if (r.type === "sndFileCancelled" || r.type === "rcvFileCancelled") return
    throw new ChatCommandError("error canceling file", r)
  }

  /**
   * Add contact to group. Requires bot to have Admin role.
   * Network usage: interactive.
   */
  async apiAddMember(groupId: number, contactId: number, memberRole: T.GroupMemberRole): Promise<T.GroupMember> {
    const r = await this.sendChatCmd(CC.APIAddMember.cmdString({groupId, contactId, memberRole}))
    if (r.type === "sentGroupInvitation") return r.member
    throw new ChatCommandError("error adding member", r)
  }

  /**
   * Add member of another group to group. Requires bot to have Admin role in the group, and direct messages allowed for its role in another group.
   * Network usage: interactive.
   */
  async apiAddMemberViaGroup(groupId: number, viaGroupId: number, groupMemberId: number, memberRole: T.GroupMemberRole): Promise<T.GroupMember> {
    const r = await this.sendChatCmd(CC.APIAddMemberViaGroup.cmdString({groupId, viaGroupId, groupMemberId, memberRole}))
    if (r.type === "sentGroupInvitationViaGroup") return r.member
    throw new ChatCommandError("error adding member", r)
  }

  /**
   * Join group.
   * Network usage: interactive.
   */
  async apiJoinGroup(groupId: number): Promise<T.GroupInfo> {
    const r = await this.sendChatCmd(CC.APIJoinGroup.cmdString({groupId}))
    if (r.type === "userAcceptedGroupSent") return r.groupInfo
    throw new ChatCommandError("error joining group", r)
  }

  /**
   * Accept group member. Requires Admin role.
   * Network usage: background.
   */
  async apiAcceptMember(groupId: number, groupMemberId: number, memberRole: T.GroupMemberRole): Promise<T.GroupMember> {
    const r = await this.sendChatCmd(CC.APIAcceptMember.cmdString({groupId, groupMemberId, memberRole}))
    if (r.type === "memberAccepted") return r.member
    throw new ChatCommandError("error accepting member", r)
  }
  
  /**
   * Set members role. Requires Admin role.
   * Network usage: background.
   */
  async apiSetMembersRole(groupId: number, groupMemberIds: number[], memberRole: T.GroupMemberRole): Promise<void> {
    const r = await this.sendChatCmd(CC.APIMembersRole.cmdString({groupId, groupMemberIds, memberRole}))
    if (r.type === "membersRoleUser") return
    throw new ChatCommandError("error setting members role", r)
  }

  /**
   * Block members. Requires Moderator role.
   * Network usage: background.
   */
  async apiBlockMembersForAll(groupId: number, groupMemberIds: number[], blocked: boolean): Promise<void> {
    const r = await this.sendChatCmd(CC.APIBlockMembersForAll.cmdString({groupId, groupMemberIds, blocked}))
    if (r.type === "membersBlockedForAllUser") return
    throw new ChatCommandError("error blocking members", r)
  }
  
  /**
   * Remove members. Requires Admin role.
   * Network usage: background.
   */
  async apiRemoveMembers(groupId: number, memberIds: number[], withMessages = false): Promise<T.GroupMember[]> {
    const r = await this.sendChatCmd(CC.APIRemoveMembers.cmdString({groupId, groupMemberIds: memberIds, withMessages}))
    if (r.type === "userDeletedMembers") return r.members
    throw new ChatCommandError("error removing member", r)
  }

  /**
   * Leave group.
   * Network usage: background.
   */
  async apiLeaveGroup(groupId: number): Promise<T.GroupInfo> {
    const r = await this.sendChatCmd(CC.APILeaveGroup.cmdString({groupId}))
    if (r.type === "leftMemberUser") return r.groupInfo
    throw new ChatCommandError("error leaving group", r)
  }

  /**
   * Get group members.
   * Network usage: no.
   */
  async apiListMembers(groupId: number): Promise<T.GroupMember[]> {
    const r = await this.sendChatCmd(CC.APIListMembers.cmdString({groupId}))
    if (r.type === "groupMembers") return r.group.members
    throw new ChatCommandError("error getting group members", r)
  }

  /**
   * Create group.
   * Network usage: no.
   */
  async apiNewGroup(userId: number, groupProfile: T.GroupProfile): Promise<T.GroupInfo> {
    const r = await this.sendChatCmd(CC.APINewGroup.cmdString({userId, groupProfile, incognito: false}))
    if (r.type === "groupCreated") return r.groupInfo
    throw new ChatCommandError("error creating group", r)
  }

  /**
   * Update group profile.
   * Network usage: background.
   */
  async apiUpdateGroupProfile(groupId: number, groupProfile: T.GroupProfile): Promise<T.GroupInfo> {
    const r = await this.sendChatCmd(CC.APIUpdateGroupProfile.cmdString({groupId, groupProfile}))
    if (r.type === "groupUpdated") return r.toGroup
    throw new ChatCommandError("error updating group", r)
  }

  /**
   * Create group link.
   * Network usage: interactive.
   */
  async apiCreateGroupLink(groupId: number, memberRole: T.GroupMemberRole): Promise<string> {
    const r = await this.sendChatCmd(CC.APICreateGroupLink.cmdString({groupId, memberRole}))
    if (r.type === "groupLinkCreated") {
      const link = r.groupLink.connLinkContact
      return link.connShortLink || link.connFullLink
    }
    throw new ChatCommandError("error creating group link", r)
  }

  /**
   * Set member role for group link.
   * Network usage: no.
   */
  async apiSetGroupLinkMemberRole(groupId: number, memberRole: T.GroupMemberRole): Promise<void> {
    const r = await this.sendChatCmd(CC.APIGroupLinkMemberRole.cmdString({groupId, memberRole}))
    if (r.type !== "groupLink") throw new ChatCommandError("error setting group link member role", r)
  }
  
  /**
   * Delete group link.
   * Network usage: background.
   */
  async apiDeleteGroupLink(groupId: number): Promise<void> {
    const r = await this.sendChatCmd(CC.APIDeleteGroupLink.cmdString({groupId}))
    if (r.type !== "groupLinkDeleted") throw new ChatCommandError("error deleting group link", r)
  }

  /**
   * Get group link.
   * Network usage: no.
   */
  async apiGetGroupLink(groupId: number): Promise<T.GroupLink> {
    const r = await this.sendChatCmd(CC.APIGetGroupLink.cmdString({groupId}))
    if (r.type === "groupLink") return r.groupLink
    throw new ChatCommandError("error getting group link", r)
  }
  
  async apiGetGroupLinkStr(groupId: number): Promise<string> {
    const link = (await this.apiGetGroupLink(groupId)).connLinkContact
    return link.connShortLink || link.connFullLink
  }

  /**
   * Create 1-time invitation link.
   * Network usage: interactive.
   */
  async apiCreateLink(userId: number): Promise<string> {
    const r = await this.sendChatCmd(CC.APIAddContact.cmdString({userId, incognito: false}))
    if (r.type === "invitation") {
      const link = r.connLinkInvitation
      return link.connShortLink || link.connFullLink
    }
    throw new ChatCommandError("error creating link", r)
  }

  /**
   * Determine SimpleX link type and if the bot is already connected via this link.
   * Network usage: interactive.
   */
  async apiConnectPlan(userId: number, connectionLink: string): Promise<[plan: T.ConnectionPlan, link: T.CreatedConnLink, planSimplexName?: T.SimplexNameInfo, otherSimplexName?: T.SimplexNameInfo]> {
    const r = await this.sendChatCmd(CC.APIConnectPlan.cmdString({userId, connectTarget: connectionLink, resolveMode: T.PlanResolveMode.Unknown}))
    if (r.type === "connectionPlan") return [r.connectionPlan, r.connLink, r.planSimplexName, r.otherSimplexName]
    throw new ChatCommandError("error getting connect plan", r)
  }

  /**
   * Connect via prepared SimpleX link. The link can be 1-time invitation link, contact address or group link
   * Network usage: interactive.
   */
  async apiConnect(userId: number, incognito: boolean, preparedLink: T.CreatedConnLink): Promise<ConnReqType> {
    const r = await this.sendChatCmd(CC.APIConnect.cmdString({userId, incognito, preparedLink_: preparedLink}))
    return this.handleConnectResult(r)
  }

  /**
   * Connect via prepared SimpleX link. The link can be 1-time invitation link, contact address or group link.
   * Returns the response with the pending connection, or with the contact when it already exists.
   * Network usage: interactive.
   */
  async apiConnectPreparedLink(userId: number, incognito: boolean, preparedLink: T.CreatedConnLink): Promise<CR.SentConfirmation | CR.SentInvitation | CR.ContactAlreadyExists> {
    const r = await this.sendChatCmd(CC.APIConnect.cmdString({userId, incognito, preparedLink_: preparedLink}))
    switch (r.type) {
      case "sentConfirmation":
      case "sentInvitation":
      case "contactAlreadyExists":
        return r
      default:
        throw new ChatCommandError("connection error", r)
    }
  }

  /**
   * Prepare contact chat from link data before connecting.
   * Network usage: no.
   */
  async apiPrepareContact(userId: number, connLink: T.CreatedConnLink, contactSLinkData: T.ContactShortLinkData, verifiedDomain?: string): Promise<T.AChat> {
    const r = await this.sendChatCmd(CC.APIPrepareContact.cmdString({userId, connLink, verifiedDomain, contactSLinkData}))
    if (r.type === "newPreparedChat") return r.chat
    throw new ChatCommandError("error preparing contact", r)
  }

  /**
   * Prepare group chat from link data before connecting.
   * Network usage: no.
   */
  async apiPrepareGroup(userId: number, connLinkContact: T.CreatedConnLink, direct: boolean, groupSLinkData: T.GroupShortLinkData, verifiedDomain?: string): Promise<T.AChat> {
    const r = await this.sendChatCmd(CC.APIPrepareGroup.cmdString({userId, connLinkContact, direct, verifiedDomain, groupSLinkData}))
    if (r.type === "newPreparedChat") return r.chat
    throw new ChatCommandError("error preparing group", r)
  }

  /**
   * Connect to prepared contact.
   * Network usage: interactive.
   */
  async apiConnectPreparedContact(contactId: number, incognito: boolean, msgContent?: T.MsgContent): Promise<CR.StartedConnectionToContact | CR.ContactAlreadyExists> {
    const r = await this.sendChatCmd(CC.APIConnectPreparedContact.cmdString({contactId, incognito, msgContent_: msgContent}))
    switch (r.type) {
      case "startedConnectionToContact":
      case "contactAlreadyExists":
        return r
      default:
        throw new ChatCommandError("error connecting to prepared contact", r)
    }
  }

  /**
   * Connect to prepared group.
   * Network usage: interactive.
   */
  async apiConnectPreparedGroup(groupId: number, incognito: boolean, msgContent?: T.MsgContent, ownerContact?: T.GroupOwnerContact): Promise<CR.StartedConnectionToGroup> {
    const r = await this.sendChatCmd(CC.APIConnectPreparedGroup.cmdString({groupId, incognito, ownerContact, msgContent_: msgContent}))
    if (r.type === "startedConnectionToGroup") return r
    throw new ChatCommandError("error connecting to prepared group", r)
  }

  /**
   * Connect to existing contact via address in its profile.
   * Network usage: interactive.
   */
  async apiConnectContactViaAddress(userId: number, incognito: boolean, contactId: number): Promise<CR.SentInvitationToContact> {
    const r = await this.sendChatCmd(CC.APIConnectContactViaAddress.cmdString({userId, incognito, contactId}))
    if (r.type === "sentInvitationToContact") return r
    throw new ChatCommandError("error connecting via contact address", r)
  }

  /**
   * Connect via SimpleX link as string in the active user profile.
   * Network usage: interactive.
   */
  async apiConnectActiveUser(connLink: string): Promise<ConnReqType> {
    const r = await this.sendChatCmd(CC.Connect.cmdString({incognito: false, connTarget_: connLink}))
    return this.handleConnectResult(r)
  }

  private handleConnectResult(r: ChatResponse): ConnReqType {
    switch (r.type) {
      case "sentConfirmation":
        return ConnReqType.Invitation
      case "sentInvitation":
        return ConnReqType.Contact
      case "contactAlreadyExists":
        throw new ChatCommandError("contact already exists", r)
      default:
        throw new ChatCommandError("connection error", r)
    }    
  }  
  
  /**
   * Accept contact request. The request is accepted in the background: messages can be sent to the contact after ContactSndReady event, or after ContactConnected event for contacts with older apps. If the acceptance fails, ContactUpdated event is sent with the contact connection status "new", and the request can be accepted again.
   * Network usage: background.
   */
  async apiAcceptContactRequest(contactReqId: number): Promise<T.Contact> {
    const r = await this.sendChatCmd(CC.APIAcceptContact.cmdString({contactReqId}))
    if (r.type === "acceptingContactRequest") return r.contact
    throw new ChatCommandError("error accepting contact request", r)
  }

  /**
   * Reject contact request. The user who sent the request is **not notified**.
   * Network usage: no.
   */
  async apiRejectContactRequest(contactReqId: number): Promise<void> {
    const r = await this.sendChatCmd(CC.APIRejectContact.cmdString({contactReqId, notify: false}))
    if (r.type === "contactRequestRejected") return
    throw new ChatCommandError("error rejecting contact request", r)
  }

  /**
   * Get contacts.
   * Network usage: no.
   */
  async apiListContacts(userId: number): Promise<T.Contact[]> {
    const r = await this.sendChatCmd(CC.APIListContacts.cmdString({userId}))
    if (r.type === "contactsList") return r.contacts
    throw new ChatCommandError("error listing contacts", r)
  }

  /**
   * Get groups.
   * Network usage: no.
   */
  async apiListGroups(userId: number, contactId?: number, search?: string): Promise<T.GroupInfo[]> {
    const r = await this.sendChatCmd(CC.APIListGroups.cmdString({userId, contactId_: contactId, search}))
    if (r.type === "groupsList") return r.groups
    throw new ChatCommandError("error listing groups", r)
  }

  /**
   * Get chat previews (paginated).
   * Network usage: no.
   *
   * Prefer this over apiListContacts / apiListGroups for any scan: those
   * methods load every record into memory in a single response and will fail
   * on large databases.
   */
  async apiGetChats(
    userId: number,
    pagination: T.PaginationByTime,
    query: T.ChatListQuery = {type: "filters", favorite: false, unread: false},
    pendingConnections = false,
  ): Promise<T.AChat[]> {
    const r = await this.sendChatCmd(CC.APIGetChats.cmdString({userId, pendingConnections, pagination, query}))
    if (r.type === "apiChats") return r.chats
    throw new ChatCommandError("error getting chats", r)
  }

  /**
   * Delete chat.
   * Network usage: background.
   */
  async apiDeleteChat(chatType: T.ChatType, chatId: number, deleteMode: T.ChatDeleteMode = {type: "full", notify: true}): Promise<void> {
    const r = await this.sendChatCmd(CC.APIDeleteChat.cmdString({chatRef: {chatType, chatId}, chatDeleteMode: deleteMode}))
    switch (chatType) {
      case T.ChatType.Direct:
        if (r.type === "contactDeleted") return
        break
      case T.ChatType.Group:
        if (r.type === "groupDeletedUser") return
        break
    }
    throw new ChatCommandError("error deleting chat", r)
  }

  /**
   * Set group custom data.
   * Network usage: no.
   */
  async apiSetGroupCustomData(groupId: number, customData?: object): Promise<void> {
    const r = await this.sendChatCmd(CC.APISetGroupCustomData.cmdString({groupId, customData}))
    if (r.type === "cmdOk") return
    throw new ChatCommandError("error setting group custom data", r)
  }

  /**
   * Set contact custom data.
   * Network usage: no.
   */
  async apiSetContactCustomData(contactId: number, customData?: object): Promise<void> {
    const r = await this.sendChatCmd(CC.APISetContactCustomData.cmdString({contactId, customData}))
    if (r.type === "cmdOk") return
    throw new ChatCommandError("error setting contact custom data", r)
  }

  /**
   * Set auto-accept member contacts.
   * Network usage: no.
   */
  async apiSetAutoAcceptMemberContacts(userId: number, onOff: boolean): Promise<void> {
    const r = await this.sendChatCmd(CC.APISetUserAutoAcceptMemberContacts.cmdString({userId, onOff}))
    if (r.type === "cmdOk") return
    throw new ChatCommandError("error setting auto-accept member contacts", r)
  }

  /**
   * Get chat items.
   * Network usage: no.
   */
  async apiGetChat(chatType: T.ChatType, chatId: number, pagination: T.ChatPagination | number): Promise<T.AChat> {
    const chatPagination: T.ChatPagination = typeof pagination === "number" ? {type: "last", count: pagination} : pagination
    const r = await this.sendChatCmd(CC.APIGetChat.cmdString({chatRef: {chatType, chatId}, chatPagination}))
    if (r.type === "apiChat") return r.chat
    throw new ChatCommandError("error getting chat", r)
  }

  /**
   * Mark messages as read.
   * Network usage: no.
   */
  async apiChatItemsRead(chatType: T.ChatType, chatId: number, chatItemIds: number[]): Promise<T.ChatInfo> {
    const r = await this.sendChatCmd(CC.APIChatItemsRead.cmdString({chatRef: {chatType, chatId}, chatItemIds}))
    if (r.type === "itemsReadForChat") return r.chatInfo
    throw new ChatCommandError("error marking chat items read", r)
  }

  /**
   * Get message information.
   * Network usage: no.
   */
  async apiGetChatItemInfo(chatType: T.ChatType, chatId: number, chatItemId: number): Promise<CR.ChatItemInfo> {
    const r = await this.sendChatCmd(CC.APIGetChatItemInfo.cmdString({chatRef: {chatType, chatId}, chatItemId}))
    if (r.type === "chatItemInfo") return r
    throw new ChatCommandError("error getting chat item info", r)
  }

  /**
   * Get contact information.
   * Network usage: no.
   */
  async apiContactInfo(contactId: number): Promise<CR.ContactInfo> {
    const r = await this.sendChatCmd(CC.APIContactInfo.cmdString({contactId}))
    if (r.type === "contactInfo") return r
    throw new ChatCommandError("error getting contact info", r)
  }

  /**
   * Get network configuration.
   * Network usage: no.
   */
  async apiGetNetworkConfig(): Promise<T.NetworkConfig> {
    const r = await this.sendChatCmd(CC.APIGetNetworkConfig.cmdString({}))
    if (r.type === "networkConfig") return r.networkConfig
    throw new ChatCommandError("error getting network config", r)
  }

  /**
   * Set network configuration.
   * Network usage: background.
   */
  async apiSetNetworkConfig(networkConfig: T.NetworkConfig): Promise<void> {
    const r = await this.sendChatCmd(CC.APISetNetworkConfig.cmdString({networkConfig}))
    if (r.type === "cmdOk") return
    throw new ChatCommandError("error setting network config", r)
  }

  /**
   * Get user servers and chat relays, grouped by operator.
   * Network usage: no.
   */
  async apiGetUserServers(userId: number): Promise<T.UserOperatorServers[]> {
    const r = await this.sendChatCmd(CC.APIGetUserServers.cmdString({userId}))
    if (r.type === "userServers") return r.userServers
    throw new ChatCommandError("error getting user servers", r)
  }

  /**
   * Get active user profile
   * Network usage: no.
   */
  async apiGetActiveUser(): Promise<T.User | undefined> {
    try {
      const r = await this.sendChatCmd(CC.ShowActiveUser.cmdString({}))
      switch (r.type) {
        case "activeUser":
          return r.user
        default:
          throw new ChatCommandError("unexpected response", r)
      }
    } catch (err) {
      const e = err as core.ChatAPIError
      if (e.chatError?.type === "error" && e.chatError.errorType.type === "noActiveUser") return undefined
      throw err
    }
  }

  /**
   * Create new user profile
   * Network usage: no.
   */
  async apiCreateActiveUser(profile?: T.Profile): Promise<T.User> {
    const r = await this.sendChatCmd(CC.CreateActiveUser.cmdString({newUser: {profile, pastTimestamp: false, userChatRelay: false, clientService: false}}))
    if (r.type === "activeUser") return r.user
    throw new ChatCommandError("unexpected response", r)
  }

  /**
   * Get all user profiles
   * Network usage: no.
   */
  async apiListUsers(): Promise<T.UserInfo[]> {
    const r = await this.sendChatCmd(CC.ListUsers.cmdString({}))
    if (r.type === "usersList") return r.users
    throw new ChatCommandError("error listing users", r)
  }

  /**
   * Set active user profile
   * Network usage: no.
   */
  async apiSetActiveUser(userId: number, viewPwd?: string): Promise<T.User> {
    const r = await this.sendChatCmd(CC.APISetActiveUser.cmdString({userId, viewPwd}))
    if (r.type === "activeUser") return r.user
    throw new ChatCommandError("error setting active user", r)
  }

  /**
   * Delete user profile.
   * Network usage: background.
   */
  async apiDeleteUser(userId: number, delSMPQueues: boolean, viewPwd?: string): Promise<void> {
    const r = await this.sendChatCmd(CC.APIDeleteUser.cmdString({userId, delSMPQueues, viewPwd}))
    if (r.type === "cmdOk") return
    throw new ChatCommandError("error deleting user", r)
  }

  /**
   * Update user profile.
   * Network usage: background.
   */
  async apiUpdateProfile(userId: number, profile: T.Profile): Promise<T.UserProfileUpdateSummary | undefined> {
    const r = await this.sendChatCmd(CC.APIUpdateProfile.cmdString({userId, profile}))
    switch (r.type) {
      case "userProfileNoChange":
        return undefined
      case "userProfileUpdated":
        return r.updateSummary
      default:
        throw new ChatCommandError("error updating profile", r)
    }
  }

  /**
   * Configure chat preference overrides for the contact.
   * Network usage: background.
   */
  async apiSetContactPrefs(contactId: number, preferences: T.Preferences): Promise<void> {
    const r = await this.sendChatCmd(CC.APISetContactPrefs.cmdString({contactId, preferences}))
    if (r.type !== "contactPrefsUpdated") throw new ChatCommandError("error setting contact prefs", r)
  }

  /**
   * Create a direct message contact with a group member.
   * Returns the created contact.
   * Network usage: interactive.
   */
  async apiCreateMemberContact(groupId: number, groupMemberId: number): Promise<T.Contact> {
    const r = await this.sendChatCmd(CC.APICreateMemberContact.cmdString({groupId, groupMemberId}))
    if (r.type === "newMemberContact") return r.contact
    throw new ChatCommandError("error creating member contact", r)
  }

  /**
   * Send a direct message invitation to a group member contact.
   * The contact must have been created with {@link apiCreateMemberContact}.
   * Network usage: background.
   */
  async apiSendMemberContactInvitation(contactId: number, message?: T.MsgContent | string): Promise<T.Contact> {
    const r = await this.sendChatCmd(CC.APISendMemberContactInvitation.cmdString({contactId, msgContent_: typeof message === "string" ? {type: "text", text: message} : message}))
    if (r.type === "newMemberContactSentInv") return r.contact
    throw new ChatCommandError("error sending member contact invitation", r)
  }
}

/**
 * Text shown as a live message while it is written, e.g. a streamed reply.
 */
export class LiveMessage {
  private tasks: Promise<void> = Promise.resolve()
  private text = ""
  private writing = false
  private timer: NodeJS.Timeout | undefined = undefined
  private item: {itemId: number, text: string} | undefined = undefined

  /**
   * @param chat - Chat API, or an object with its methods to send, update and delete messages.
   * @param {T.ChatType} chatType - Chat type.
   * @param {number} chatId - Contact or group ID.
   * @param {number} [interval=3000] - Minimum interval between updates of the live message, in milliseconds.
   * @param onError - Error handler for sending, updating and deleting messages. Errors are logged when it is omitted.
   */
  constructor(
    private readonly chat: Pick<ChatApi, "apiSendMessages" | "apiUpdateChatItem" | "apiDeleteChatItems">,
    private readonly chatType: T.ChatType,
    private readonly chatId: number,
    private readonly interval = 3000,
    private readonly onError: (error: unknown) => void = e => console.log("live message error", e)
  ) {}

  /**
   * Set the text of the live message.
   * The first text is sent at once; later texts update the message at most once per interval.
   */
  update(text: string): void {
    this.text = text
    if (!this.writing) {
      this.writing = true
      this.queueText(text, true)
    } else if (this.timer === undefined) {
      this.timer = setTimeout(() => {
        this.timer = undefined
        this.queueText(this.text, true)
      }, this.interval)
    }
  }

  /**
   * Finalize the live message with the text, or with the last text when omitted.
   * A message without text is deleted. The next update starts a new live message.
   * `priority`: the priority of the final message, -1 silent, 0 or omitted normal, 1 high (groups only, for roles allowed by the group preference).
   * The returned promise resolves after all queued commands complete.
   */
  end(text = this.text, priority?: number): Promise<void> {
    clearTimeout(this.timer)
    this.timer = undefined
    this.text = ""
    this.writing = false
    this.queueText(text, false, priority)
    return this.tasks
  }

  private queueText(text: string, live: boolean, priority?: number): void {
    this.tasks = this.tasks.then(() => this.showText(text, live, priority)).catch(this.onError)
  }

  private async showText(text: string, live: boolean, priority?: number): Promise<void> {
    try {
      await this.showMessage(text, live, priority)
    } finally {
      if (!live) this.item = undefined
    }
  }

  private async showMessage(text: string, live: boolean, priority?: number): Promise<void> {
    const item = this.item
    if (item === undefined) {
      if (live || text !== "") {
        const [{chatItem}] = await this.chat.apiSendMessages([this.chatType, this.chatId], [{msgContent: {type: "text", text}, mentions: {}, priority}], live)
        this.item = live ? {itemId: chatItem.meta.itemId, text} : undefined
      }
    } else if (!live && text === "") {
      await this.chat.apiDeleteChatItems(this.chatType, this.chatId, [item.itemId], T.CIDeleteMode.Broadcast)
      this.item = undefined
    } else if (!live || text !== item.text) {
      await this.chat.apiUpdateChatItem(this.chatType, this.chatId, item.itemId, {type: "text", text}, live, priority)
      this.item = live ? {itemId: item.itemId, text} : undefined
    }
  }
}
