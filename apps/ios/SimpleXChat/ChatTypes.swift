//
//  ChatModel.swift
//  SimpleX NSE
//
//  Created by Evgeny on 26/04/2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/state.md | spec/api.md

import Foundation
import SwiftUI

// version to establishing direct connection with a group member (xGrpDirectInvVRange in core)
public let CREATE_MEMBER_CONTACT_VERSION = 2

// version to receive reports (MCReport)
public let REPORTS_VERSION = 12

// support group knocking (MsgScope)
public let GROUP_KNOCKING_VERSION = 15

public let CALL_RECONNECT_VERSION = 22

public let LINK_NOTICE_VERSION = 23

public let bansGuideLink = URL(string: "https://simplex.chat/docs/guide/secret-groups.html#blocking-members")!

public let contentModerationPostLink = URL(string: "https://simplex.chat/blog/20250114-simplex-network-large-groups-privacy-preserving-content-moderation.html#preventing-server-abuse-without-compromising-e2e-encryption")!

public let previewDate = Date(timeIntervalSince1970: 1_736_936_100)

public struct User: Identifiable, Decodable, UserLike, NamedChat, Hashable {
    public var userId: Int64
    public var agentUserId: String
    var userContactId: Int64
    var localDisplayName: ContactName
    public var profile: LocalProfile
    public var fullPreferences: FullPreferences
    public var activeUser: Bool
    public var activeOrder: Int64

    public var displayName: String { get { profile.displayName } }
    public var fullName: String { get { profile.fullName } }
    public var shortDescr: String? { profile.shortDescr }
    public var profileDescription: String? { profile.description }
    public var image: String? { get { profile.image } }
    public var localAlias: String { get { "" } }

    public var showNtfs: Bool
    public var sendRcptsContacts: Bool
    public var sendRcptsSmallGroups: Bool
    public var autoAcceptMemberContacts: Bool
    public var autoAcceptGroupInvitations: Bool
    public var viewPwdHash: UserPwdHash?
    public var uiThemes: ThemeModeOverrides?
    public var userChatRelay: Bool

    public var id: Int64 { userId }

    public var hidden: Bool { viewPwdHash != nil }

    public var showNotifications: Bool {
        activeUser || showNtfs
    }

    public var addressShared: Bool {
        profile.contactLink != nil
    }

    public static let sampleData = User(
        userId: 1,
        agentUserId: "abc",
        userContactId: 1,
        localDisplayName: "alice",
        profile: LocalProfile.sampleData,
        fullPreferences: FullPreferences.sampleData,
        activeUser: true,
        activeOrder: 0,
        showNtfs: true,
        sendRcptsContacts: true,
        sendRcptsSmallGroups: false,
        autoAcceptMemberContacts: false,
        autoAcceptGroupInvitations: false,
        userChatRelay: false
    )
}

public struct UserRef: Identifiable, Decodable, UserLike, Hashable {
    public var userId: Int64
    public var localDisplayName: ContactName

    public var id: Int64 { userId }
}

public protocol UserLike: Identifiable {
    var userId: Int64  { get }
}

public struct UserPwdHash: Decodable, Hashable {
    public var hash: String
    public var salt: String
}

public struct UserInfo: Decodable, Identifiable, Hashable {
    public var user: User
    public var unreadCount: Int

    public init(user: User, unreadCount: Int) {
        self.user = user
        self.unreadCount = unreadCount
    }

    public var id: Int64 { user.userId }

    public static let sampleData = UserInfo(
        user: User.sampleData,
        unreadCount: 1
    )
}

public typealias ContactName = String

public typealias GroupName = String

public struct Profile: Codable, NamedChat, Hashable {
    public init(
        displayName: String,
        fullName: String,
        shortDescr: String? = nil,
        description: String? = nil,
        image: String? = nil,
        contactLink: String? = nil,
        preferences: Preferences? = nil,
        peerType: ChatPeerType? = nil,
        contactDomain: SimplexDomainClaim? = nil
    ) {
        self.displayName = displayName
        self.fullName = fullName
        self.shortDescr = shortDescr
        self.description = description
        self.image = image
        self.contactLink = contactLink
        self.preferences = preferences
        self.peerType = peerType
        self.contactDomain = contactDomain
    }

    public var displayName: String
    public var fullName: String
    public var shortDescr: String?
    public var description: String?
    public var image: String?
    public var contactLink: String?
    public var preferences: Preferences?
    public var peerType: ChatPeerType?
    // the badge proof from the wire profile - opaque to the UI, round-tripped to the core (apiPrepareContact)
    public var badge: BadgeProof?
    public var localAlias: String { get { "" } }
    public var contactDomain: SimplexDomainClaim?

    public var profileDescription: String? { description }

    var profileViewName: String {
        (fullName == "" || displayName == fullName) ? displayName : "\(displayName) (\(fullName))"
    }

    public static let sampleData = Profile(
        displayName: "alice",
        fullName: "Alice"
    )
}

public struct LocalProfile: Codable, NamedChat, Hashable {
    public init(
        profileId: Int64,
        displayName: String,
        fullName: String,
        shortDescr: String? = nil,
        description: String? = nil,
        image: String? = nil,
        contactLink: String? = nil,
        preferences: Preferences? = nil,
        peerType: ChatPeerType? = nil,
        localBadge: LocalBadge? = nil,
        localAlias: String,
        contactDomain: SimplexDomainClaim? = nil,
        contactDomainVerified: DomainVerification? = nil
    ) {
        self.profileId = profileId
        self.displayName = displayName
        self.fullName = fullName
        self.shortDescr = shortDescr
        self.description = description
        self.image = image
        self.contactLink = contactLink
        self.preferences = preferences
        self.peerType = peerType
        self.localBadge = localBadge
        self.localAlias = localAlias
        self.contactDomain = contactDomain
        self.contactDomainVerified = contactDomainVerified
    }

    public var profileId: Int64
    public var displayName: String
    public var fullName: String
    public var shortDescr: String?
    public var description: String?
    public var image: String?
    public var contactLink: String?
    public var preferences: Preferences?
    public var peerType: ChatPeerType?
    public var localBadge: LocalBadge?
    public var localAlias: String
    public var contactDomain: SimplexDomainClaim?
    public var contactDomainVerified: DomainVerification?

    public var profileDescription: String? { description }

    var profileViewName: String {
        localAlias == ""
        ? (fullName == "" || displayName == fullName) ? displayName : "\(displayName) (\(fullName))"
        : localAlias
    }

    static let sampleData = LocalProfile(
        profileId: 1,
        displayName: "alice",
        fullName: "Alice",
        preferences: Preferences.sampleData,
        localAlias: ""
    )
}

public enum ChatPeerType: Hashable {
    case human
    case bot
    case business
    case agent
    case unknown(String)

    public var text: String {
        switch self {
        case .human: "human"
        case .bot: "bot"
        case .business: "business"
        case .agent: "agent"
        case let .unknown(s): s
        }
    }
}

extension ChatPeerType: Codable {
    public init(from decoder: Decoder) throws {
        switch try decoder.singleValueContainer().decode(String.self) {
        case "human": self = .human
        case "bot": self = .bot
        case "business": self = .business
        case "agent": self = .agent
        case let s: self = .unknown(s)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var c = encoder.singleValueContainer()
        try c.encode(text)
    }
}

public enum ChatLayout: Hashable {
    case classic
    case terminal
    case unknown(String)

    public var known: ChatLayout? {
        if case .unknown = self { nil } else { self }
    }

    public var displayName: String {
        switch self {
        case .classic: NSLocalizedString("Classic", comment: "chat layout")
        case .terminal: NSLocalizedString("Flat", comment: "chat layout")
        case let .unknown(text): text
        }
    }
}

extension ChatLayout: RawRepresentable {
    public init(rawValue: String) {
        switch rawValue {
        case "classic": self = .classic
        case "terminal": self = .terminal
        default: self = .unknown(rawValue)
        }
    }

    public var rawValue: String {
        switch self {
        case .classic: "classic"
        case .terminal: "terminal"
        case let .unknown(s): s
        }
    }
}

extension ChatLayout: Codable {
    public init(from decoder: Decoder) throws {
        self.init(rawValue: try decoder.singleValueContainer().decode(String.self))
    }

    public func encode(to encoder: Encoder) throws {
        var c = encoder.singleValueContainer()
        try c.encode(rawValue)
    }
}

public func peerTypeIcon(_ peerType: ChatPeerType?, person: Image = Image(systemName: "person.crop.circle.fill"), agent: Image = Image("agent")) -> Image {
    switch peerType {
    case .bot: Image(systemName: "cube.fill")
    case .agent: agent
    default: person
    }
}

// Supporter badge. The credential/proof bytes stay core-side; the UI only sees the disclosed type + status.
// Unknown types keep their string so a verified badge's real name can be shown, while the icon falls back to supporter.
public enum BadgeType: Hashable {
    case supporter
    case legend
    case investor
    case unknown(String)

    // the disclosed (signed) type name, shown to the user for verified badges
    public var text: String {
        switch self {
        case .supporter: "supporter"
        case .legend: "legend"
        case .investor: "investor"
        case let .unknown(s): s
        }
    }
}

extension BadgeType: Codable {
    public init(from decoder: Decoder) throws {
        switch try decoder.singleValueContainer().decode(String.self) {
        case "supporter": self = .supporter
        case "legend": self = .legend
        case "investor": self = .investor
        case let s: self = .unknown(s)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var c = encoder.singleValueContainer()
        try c.encode(text)
    }
}

public enum BadgeStatus: String, Codable {
    case active
    case expired
    // expired over a month ago - the badge is not shown at all
    case expiredOld
    case failed
    // signed with a key index this app version does not know - shown as a warning
    case unknownKey
}

public struct BadgeInfo: Codable, Hashable {
    public var badgeType: BadgeType
    public var badgeExpiry: Date
    public var badgeExtra: String

    public init(badgeType: BadgeType, badgeExpiry: Date, badgeExtra: String = "") {
        self.badgeType = badgeType
        self.badgeExpiry = badgeExpiry
        self.badgeExtra = badgeExtra
    }
}

public struct LocalBadge: Codable, Hashable {
    public var badge: BadgeInfo
    public var status: BadgeStatus

    public init(badge: BadgeInfo, status: BadgeStatus) {
        self.badge = badge
        self.status = status
    }
}

// paidThrough is the only date to show the user: BadgeInfo.badgeExpiry is the credential's expiry,
// which outlives entitlement so the credential's window can cover a renewal.
// Decodable only: BadgeIssueFailure below is, and nothing encodes badge state.
public struct BadgeState: Decodable, Hashable {
    public var badgePurchaseId: Int64
    public var purchaseKey: String
    public var badgeType: BadgeType
    public var shown: Bool
    public var monthsLeft: Int
    public var paidThrough: Date
    public var renewsAt: Date?
    public var willRenew: Bool
    public var alert: BadgeAlert?
    public var issueError: BadgeIssueError?
    public var nextWakeAt: Date?
    public var subscription: BadgeSubscription?

    public var paidThroughText: String { badgeDateText(paidThrough) }
}

public struct BadgeSubscription: Decodable, Hashable {
    public var planMonths: Int
    // nil until the service or the device's store has been asked
    public var status: BadgeSubscriptionState?
    // the store's reference: Apple's original transaction id, or a hash of Play's token
    public var transactionRef: String?
}

// the store's state as last observed; a newer core may know a state this version does not
public enum BadgeSubscriptionState: Decodable, Hashable {
    case renewing
    case cancelled
    case billingRetry
    case ended
    case unknown

    // as /_badge subscription takes it, which accepts only the four known states
    public var text: String {
        switch self {
        case .renewing: "renewing"
        case .cancelled: "cancelled"
        case .billingRetry: "billingRetry"
        case .ended: "ended"
        case .unknown: "unknown"
        }
    }

    public init(from decoder: Decoder) throws {
        switch try decoder.singleValueContainer().decode(String.self) {
        case "renewing": self = .renewing
        case "cancelled": self = .cancelled
        case "billingRetry": self = .billingRetry
        case "ended": self = .ended
        default: self = .unknown
        }
    }
}

public struct BadgeIssueError: Decodable, Hashable {
    public var failedSince: Date
    public var lastAttemptAt: Date
    public var reason: BadgeIssueFailure
}

public enum BadgeIssueFailure: Decodable, Hashable {
    // retryable is the service's own view of transience: it gave retryAfter
    case serviceError(code: StoreServiceErrorCode, retryable: Bool)
    case serviceTimeout
    case network(agentError: String)
    case invalidCredential
    case unexpected(message: String)

    public var text: String {
        switch self {
        case let .serviceError(code, _):
            badgeServiceErrorText(code)
                ?? String.localizedStringWithFormat(NSLocalizedString("The badge service refused the renewal: %@", comment: "badge renewal error"), code.text)
        case .serviceTimeout: NSLocalizedString("The badge service did not respond.", comment: "badge renewal error")
        case .network: NSLocalizedString("The badge service could not be reached.", comment: "badge renewal error")
        case .invalidCredential: NSLocalizedString("The badge issued by the service cannot be verified.", comment: "badge renewal error")
        case let .unexpected(message):
            String.localizedStringWithFormat(NSLocalizedString("Unexpected error: %@", comment: "badge renewal error"), message)
        }
    }

    public var purchaseText: String {
        switch self {
        case let .serviceError(code, _):
            badgeServiceErrorText(code)
                ?? String.localizedStringWithFormat(NSLocalizedString("The badge service refused the purchase: %@", comment: "badge purchase error"), code.text)
        case .invalidCredential: NSLocalizedString("This app version cannot verify this badge. Please update the app.", comment: "alert message")
        case .serviceTimeout, .network, .unexpected: text
        }
    }

    public var purchaseAlertTitle: String {
        switch self {
        case .serviceError(.testPurchase, _):
            NSLocalizedString("Sandbox purchase", comment: "alert title")
        default: NSLocalizedString("Purchase error", comment: "alert title")
        }
    }

    // the stored form, for support
    public var tag: String {
        switch self {
        case let .serviceError(code, retryable): "serviceError \(retryable ? "retry" : "final") \(code.text)"
        case .serviceTimeout: "serviceTimeout"
        case let .network(agentError): "network \(agentError)"
        case .invalidCredential: "invalidCredential"
        case let .unexpected(message): "unexpected \(message)"
        }
    }
}

public struct StatementEntry: Codable, Hashable {
    public var entryId: String
    public var changeMonths: Int
    public var balanceMonths: Int
    public var balanceStartTs: Date
    public var balanceAnchorTs: Date
    public var balanceBadgeType: BadgeType
    public var wasPausedSince: Date?
    public var createdAt: Date
    public var entryType: StatementEntryType
}

public enum StatementEntryType: Codable, Hashable {
    case credit(StatementCreditType)
    case debit(StatementDebitType)

    enum CodingKeys: String, CodingKey {
        case type
        case credit
        case debit
    }

    public init(from decoder: Decoder) throws {
        let container = try decoder.container(keyedBy: CodingKeys.self)
        let type = try container.decode(String.self, forKey: .type)
        switch type {
        case "credit": self = .credit(try container.decode(StatementCreditType.self, forKey: .credit))
        case "debit": self = .debit(try container.decode(StatementDebitType.self, forKey: .debit))
        default: throw DecodingError.dataCorruptedError(forKey: .type, in: container, debugDescription: "unknown entry type \(type)")
        }
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        switch self {
        case let .credit(c):
            try container.encode("credit", forKey: .type)
            try container.encode(c, forKey: .credit)
        case let .debit(d):
            try container.encode("debit", forKey: .type)
            try container.encode(d, forKey: .debit)
        }
    }

    public var text: String {
        switch self {
        case let .credit(c): c.text
        case let .debit(d): d.text
        }
    }
}

// the service is deployed ahead of clients, so a type this version does not know keeps its tag
public enum StatementCreditType: Codable, Hashable {
    case payment(invoiceId: String?)
    case code
    case charge(chargeId: String)
    case support
    case transferIn(fromPurchaseKey: String)
    case opening
    case unknown(type: String)

    enum CodingKeys: String, CodingKey {
        case type
        case invoiceId
        case chargeId
        case fromPurchaseKey
    }

    public init(from decoder: Decoder) throws {
        let container = try decoder.container(keyedBy: CodingKeys.self)
        let type = try container.decode(String.self, forKey: .type)
        switch type {
        case "payment": self = .payment(invoiceId: try container.decodeIfPresent(String.self, forKey: .invoiceId))
        case "code": self = .code
        case "charge": self = .charge(chargeId: try container.decode(String.self, forKey: .chargeId))
        case "support": self = .support
        case "transferIn": self = .transferIn(fromPurchaseKey: try container.decode(String.self, forKey: .fromPurchaseKey))
        case "opening": self = .opening
        default: self = .unknown(type: type)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        try container.encode(text, forKey: .type)
        switch self {
        case let .payment(invoiceId): try container.encodeIfPresent(invoiceId, forKey: .invoiceId)
        case let .charge(chargeId): try container.encode(chargeId, forKey: .chargeId)
        case let .transferIn(fromPurchaseKey): try container.encode(fromPurchaseKey, forKey: .fromPurchaseKey)
        case .code, .support, .opening, .unknown: ()
        }
    }

    public var text: String {
        switch self {
        case .payment: "payment"
        case .code: "code"
        case .charge: "charge"
        case .support: "support"
        case .transferIn: "transferIn"
        case .opening: "opening"
        case let .unknown(type): type
        }
    }
}

public enum StatementDebitType: Codable, Hashable {
    case refund
    case upgrade(toPurchaseKey: String)
    case transferOut(toPurchaseKey: String)
    case support
    case badge
    case lapse
    case unknown(type: String)

    enum CodingKeys: String, CodingKey {
        case type
        case toPurchaseKey
    }

    public init(from decoder: Decoder) throws {
        let container = try decoder.container(keyedBy: CodingKeys.self)
        let type = try container.decode(String.self, forKey: .type)
        switch type {
        case "refund": self = .refund
        case "upgrade": self = .upgrade(toPurchaseKey: try container.decode(String.self, forKey: .toPurchaseKey))
        case "transferOut": self = .transferOut(toPurchaseKey: try container.decode(String.self, forKey: .toPurchaseKey))
        case "support": self = .support
        case "badge": self = .badge
        case "lapse": self = .lapse
        default: self = .unknown(type: type)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        try container.encode(text, forKey: .type)
        switch self {
        case let .upgrade(toPurchaseKey), let .transferOut(toPurchaseKey): try container.encode(toPurchaseKey, forKey: .toPurchaseKey)
        case .refund, .support, .badge, .lapse, .unknown: ()
        }
    }

    public var text: String {
        switch self {
        case .refund: "refund"
        case .upgrade: "upgrade"
        case .transferOut: "transferOut"
        case .support: "support"
        case .badge: "badge"
        case .lapse: "lapse"
        case let .unknown(type): type
        }
    }
}

public struct BadgeAlert: Codable, Hashable {
    public var kind: BadgeAlertKind
    public var episode: String
    public var date: Date
    public var price: BadgeAlertPrice?

    public var dateText: String { badgeDateText(date) }
}

public func badgeDateText(_ date: Date) -> String {
    DateFormatter.localizedString(from: date, dateStyle: .long, timeStyle: .none)
}

public struct BadgeAlertPrice: Codable, Hashable {
    public var amount: Int64
    public var currency: String
}

// a kind added by a newer core decodes, so the badge state still does, and shows no banner
public enum BadgeAlertKind: Codable, Hashable {
    case renewalApproaching
    case paymentIssue
    case subscriptionCancelled
    case subscriptionEnded
    case prepaidEnding
    case supportEnded
    case issueFailed
    case unknown(String)

    public var text: String {
        switch self {
        case .renewalApproaching: "renewalApproaching"
        case .paymentIssue: "paymentIssue"
        case .subscriptionCancelled: "subscriptionCancelled"
        case .subscriptionEnded: "subscriptionEnded"
        case .prepaidEnding: "prepaidEnding"
        case .supportEnded: "supportEnded"
        case .issueFailed: "issueFailed"
        case let .unknown(s): s
        }
    }

    public init(from decoder: Decoder) throws {
        switch try decoder.singleValueContainer().decode(String.self) {
        case "renewalApproaching": self = .renewalApproaching
        case "paymentIssue": self = .paymentIssue
        case "subscriptionCancelled": self = .subscriptionCancelled
        case "subscriptionEnded": self = .subscriptionEnded
        case "prepaidEnding": self = .prepaidEnding
        case "supportEnded": self = .supportEnded
        case "issueFailed": self = .issueFailed
        case let s: self = .unknown(s)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        try container.encode(text)
    }
}

// the wire proof carried on a profile - opaque to the UI, only round-tripped back to the core (apiPrepareContact)
public struct BadgeProof: Codable, Hashable {
    public var badgeKeyIdx: Int
    public var presHeader: String
    public var proof: String
    public var badgeInfo: BadgeInfo
}

public func toLocalProfile (_ profileId: Int64, _ profile: Profile, _ localAlias: String) -> LocalProfile {
    LocalProfile(
        profileId: profileId,
        displayName: profile.displayName,
        fullName: profile.fullName,
        shortDescr: profile.shortDescr,
        description: profile.description,
        image: profile.image,
        contactLink: profile.contactLink,
        preferences: profile.preferences,
        peerType: profile.peerType,
        localAlias: localAlias,
        contactDomain: profile.contactDomain
    )
}

public func fromLocalProfile (_ profile: LocalProfile) -> Profile {
    Profile(
        displayName: profile.displayName,
        fullName: profile.fullName,
        shortDescr: profile.shortDescr,
        description: profile.description,
        image: profile.image,
        contactLink: profile.contactLink,
        preferences: profile.preferences,
        peerType: profile.peerType
    )
}

public struct UserProfileUpdateSummary: Decodable, Hashable {
    public var updateSuccesses: Int
    public var updateFailures: Int
    public var changedContacts: [Contact]
}

public enum ChatType: String, Hashable {
    case direct = "@"
    case group = "#"
    case local = "*"
    case contactRequest = "<@"
    case contactConnection = ":"
}

public protocol NamedChat {
    var displayName: String { get }
    var fullName: String { get }
    var shortDescr: String? { get }
    var profileDescription: String? { get }
    var image: String? { get }
    var localAlias: String { get }
}

extension NamedChat {
    public var profileDescription: String? { nil }

    public var chatViewName: String {
        localAlias == ""
        ? displayName + (fullName == "" || fullName == displayName ? "" : " / \(fullName)")
        : localAlias
    }
}

public typealias ChatId = String

public struct FullPreferences: Decodable, Equatable, Hashable {
    public var timedMessages: TimedMessagesPreference
    public var fullDelete: SimplePreference
    public var reactions: SimplePreference
    public var voice: SimplePreference
    public var files: SimplePreference
    public var calls: SimplePreference
    public var commands: [ChatBotCommand]

    public init(
        timedMessages: TimedMessagesPreference,
        fullDelete: SimplePreference,
        reactions: SimplePreference,
        voice: SimplePreference,
        files: SimplePreference,
        calls: SimplePreference,
        commands: [ChatBotCommand]
    ) {
        self.timedMessages = timedMessages
        self.fullDelete = fullDelete
        self.reactions = reactions
        self.voice = voice
        self.files = files
        self.calls = calls
        self.commands = commands
    }

    public static let sampleData = FullPreferences(
        timedMessages:  TimedMessagesPreference(allow: .no),
        fullDelete: SimplePreference(allow: .no),
        reactions: SimplePreference(allow: .yes),
        voice: SimplePreference(allow: .yes),
        files: SimplePreference(allow: .always),
        calls: SimplePreference(allow: .yes),
        commands: []
    )
}

public struct Preferences: Codable, Hashable {
    public var timedMessages: TimedMessagesPreference?
    public var fullDelete: SimplePreference?
    public var reactions: SimplePreference?
    public var voice: SimplePreference?
    public var files: SimplePreference?
    public var calls: SimplePreference?
    public var commands: [ChatBotCommand]?

    public init(
        timedMessages: TimedMessagesPreference?,
        fullDelete: SimplePreference?,
        reactions: SimplePreference?,
        voice: SimplePreference?,
        files: SimplePreference?,
        calls: SimplePreference?,
        commands: [ChatBotCommand]?
    ) {
        self.timedMessages = timedMessages
        self.fullDelete = fullDelete
        self.reactions = reactions
        self.voice = voice
        self.files = files
        self.calls = calls
        self.commands = commands
    }

    func copy(
        timedMessages: TimedMessagesPreference? = nil,
        fullDelete: SimplePreference? = nil,
        reactions: SimplePreference? = nil,
        voice: SimplePreference? = nil,
        files: SimplePreference? = nil,
        calls: SimplePreference? = nil,
        commands: [ChatBotCommand]? = nil
    ) -> Preferences {
        Preferences(
            timedMessages: timedMessages ?? self.timedMessages,
            fullDelete: fullDelete ?? self.fullDelete,
            reactions: reactions ?? self.reactions,
            voice: voice ?? self.voice,
            files: files ?? self.files,
            calls: calls ?? self.calls,
            commands: commands ?? self.commands
        )
    }

    public func setAllowed(_ feature: ChatFeature, allowed: FeatureAllowed = .yes, param: Int? = nil) -> Preferences {
        switch feature {
        case .timedMessages: return copy(timedMessages: TimedMessagesPreference(allow: allowed, ttl: param ?? timedMessages?.ttl))
        case .fullDelete: return copy(fullDelete: SimplePreference(allow: allowed))
        case .reactions: return copy(reactions: SimplePreference(allow: allowed))
        case .voice: return copy(voice: SimplePreference(allow: allowed))
        case .files: return copy(voice: SimplePreference(allow: allowed))
        case .calls: return copy(calls: SimplePreference(allow: allowed))
        }
    }

    public static let sampleData = Preferences(
        timedMessages: TimedMessagesPreference(allow: .no),
        fullDelete: SimplePreference(allow: .no),
        reactions: SimplePreference(allow: .yes),
        voice: SimplePreference(allow: .yes),
        files: SimplePreference(allow: .always),
        calls: SimplePreference(allow: .yes),
        commands: nil
    )
}

public indirect enum ChatBotCommand: Hashable {
    case command(keyword: String, label: String, params: String?)
    case menu(label: String, commands: [ChatBotCommand])

    enum CodingKeys: String, CodingKey {
        case type
        case keyword
        case label
        case params
        case hidden
        case commands
    }
}

extension ChatBotCommand: Decodable {
    public init(from decoder: Decoder) throws {
        let c = try decoder.container(keyedBy: CodingKeys.self)
        let type = try c.decode(String.self, forKey: CodingKeys.type)
        switch type {
        case "command":
            let keyword = try c.decode(String.self, forKey: CodingKeys.keyword)
            let label = try c.decode(String.self, forKey: CodingKeys.label)
            let params = c.contains(CodingKeys.params) ? try c.decode((String?).self, forKey: CodingKeys.params) : nil
            self = .command(keyword: keyword, label: label, params: params)
        case "menu":
            let label = try c.decode(String.self, forKey: CodingKeys.label)
            let commands = try c.decode(([ChatBotCommand]).self, forKey: CodingKeys.commands)
            self = .menu(label: label, commands: commands)
        default:
            throw DecodingError.dataCorruptedError(forKey: CodingKeys.type, in: c, debugDescription: "Unsupported command type: \(type)")
        }
    }
}

extension ChatBotCommand: Encodable {
    public func encode(to encoder: Encoder) throws {
        var c = encoder.container(keyedBy: CodingKeys.self)
        switch self {
        case let .command(keyword, label, params):
            try c.encode("command", forKey: .type)
            try c.encode(keyword, forKey: .keyword)
            try c.encode(label, forKey: .label)
            if let params { try c.encode(params, forKey: .params) }
        case let .menu(label, commands):
            try c.encode("menu", forKey: .type)
            try c.encode(label, forKey: .label)
            try c.encode(commands, forKey: .commands)
        }
    }
}

public func fullPreferencesToPreferences(_ fullPreferences: FullPreferences) -> Preferences {
    Preferences(
        timedMessages: fullPreferences.timedMessages,
        fullDelete: fullPreferences.fullDelete,
        reactions: fullPreferences.reactions,
        voice: fullPreferences.voice,
        files: fullPreferences.files,
        calls: fullPreferences.calls,
        commands: fullPreferences.commands
    )
}

public protocol Preference: Codable, Equatable, Hashable {
    var allow: FeatureAllowed { get set }
}

public struct SimplePreference: Preference, Hashable {
    public var allow: FeatureAllowed

    public init(allow: FeatureAllowed) {
        self.allow = allow
    }
}

public struct TimedMessagesPreference: Preference, Hashable {
    public var allow: FeatureAllowed
    public var ttl: Int?

    public init(allow: FeatureAllowed, ttl: Int? = nil) {
        self.allow = allow
        self.ttl = ttl
    }

    public static var ttlValues: [Int?] {
        [600, 3600, 86400, 7 * 86400, 30 * 86400, 3 * 30 * 86400, nil]
    }

    public static var profileLevelTTLValues: [Int?] {
        [7 * 86400, 30 * 86400, 3 * 30 * 86400, nil]
    }
}

public enum CustomTimeUnit: Hashable {
    case second
    case minute
    case hour
    case day
    case week
    case month

    public var toSeconds: Int {
        switch self {
        case .second: return 1
        case .minute: return 60
        case .hour: return 3600
        case .day: return 86400
        case .week: return 7 * 86400
        case .month: return 30 * 86400
        }
    }

    public var text: String {
        switch self {
        case .second: return NSLocalizedString("seconds", comment: "time unit")
        case .minute: return NSLocalizedString("minutes", comment: "time unit")
        case .hour: return NSLocalizedString("hours", comment: "time unit")
        case .day: return NSLocalizedString("days", comment: "time unit")
        case .week: return NSLocalizedString("weeks", comment: "time unit")
        case .month: return NSLocalizedString("months", comment: "time unit")
        }
    }

    public static func toTimeUnit(seconds: Int) -> (CustomTimeUnit, Int) {
        let tryUnits = [month, week, day, hour, minute]
        var selectedUnit: (CustomTimeUnit, Int)? = nil
        for unit in tryUnits {
            let (v, r) = divMod(seconds, by: unit.toSeconds)
            if r == 0 {
                selectedUnit = (unit, v)
                break
            }
        }
        return selectedUnit ?? (CustomTimeUnit.second, seconds)
    }

    private static func divMod(_ n: Int, by d: Int) -> (Int, Int) {
        (n / d, n % d)
    }

    public static func toText(seconds: Int) -> String {
        let (unit, value) = toTimeUnit(seconds: seconds)
        switch unit {
        case .second:
            return String.localizedStringWithFormat(NSLocalizedString("%d sec", comment: "time interval"), value)
        case .minute:
            return String.localizedStringWithFormat(NSLocalizedString("%d min", comment: "time interval"), value)
        case .hour:
            return value == 1
            ? NSLocalizedString("1 hour", comment: "time interval")
            : String.localizedStringWithFormat(NSLocalizedString("%d hours", comment: "time interval"), value)
        case .day:
            return value == 1
            ? NSLocalizedString("1 day", comment: "time interval")
            : String.localizedStringWithFormat(NSLocalizedString("%d days", comment: "time interval"), value)
        case .week:
            return value == 1
            ? NSLocalizedString("1 week", comment: "time interval")
            : String.localizedStringWithFormat(NSLocalizedString("%d weeks", comment: "time interval"), value)
        case .month:
            return value == 1
            ? NSLocalizedString("1 month", comment: "time interval")
            : String.localizedStringWithFormat(NSLocalizedString("%d months", comment: "time interval"), value)
        }
    }

    public static func toShortText(seconds: Int) -> LocalizedStringKey {
        let (unit, value) = toTimeUnit(seconds: seconds)
        switch unit {
        case .second: return "\(value)s"
        case .minute: return "\(value)m"
        case .hour: return "\(value)h"
        case .day: return "\(value)d"
        case .week: return "\(value)w"
        case .month: return "\(value)mth"
        }
    }
}


public func timeText(_ seconds: Int?) -> String {
    guard let seconds = seconds else { return NSLocalizedString("off", comment: "time to disappear") }
    if seconds == 0 { return NSLocalizedString("0 sec", comment: "time to disappear") }
    return CustomTimeUnit.toText(seconds: seconds)
}

public func shortTimeText(_ seconds: Int?) -> LocalizedStringKey {
    guard let seconds = seconds else { return "off" }
    if seconds == 0 { return "0s" }
    return CustomTimeUnit.toShortText(seconds: seconds)
}

public struct ContactUserPreferences: Decodable, Hashable {
    public var timedMessages: ContactUserPreference<TimedMessagesPreference>
    public var fullDelete: ContactUserPreference<SimplePreference>
    public var reactions: ContactUserPreference<SimplePreference>
    public var voice: ContactUserPreference<SimplePreference>
    public var files: ContactUserPreference<SimplePreference>
    public var calls: ContactUserPreference<SimplePreference>
    public var commands: [ChatBotCommand]?

    public init(
        timedMessages: ContactUserPreference<TimedMessagesPreference>,
        fullDelete: ContactUserPreference<SimplePreference>,
        reactions: ContactUserPreference<SimplePreference>,
        voice: ContactUserPreference<SimplePreference>,
        files: ContactUserPreference<SimplePreference>,
        calls: ContactUserPreference<SimplePreference>,
        commands: [ChatBotCommand]?
    ) {
        self.timedMessages = timedMessages
        self.fullDelete = fullDelete
        self.reactions = reactions
        self.voice = voice
        self.files = files
        self.calls = calls
        self.commands = commands
    }

    public static let sampleData = ContactUserPreferences(
        timedMessages: ContactUserPreference<TimedMessagesPreference>(
            enabled: FeatureEnabled(forUser: true, forContact: true),
            userPreference: ContactUserPref<TimedMessagesPreference>.user(preference: TimedMessagesPreference(allow: .yes)),
            contactPreference: TimedMessagesPreference(allow: .yes)
        ),
        fullDelete: ContactUserPreference<SimplePreference>(
            enabled: FeatureEnabled(forUser: false, forContact: false),
            userPreference: ContactUserPref<SimplePreference>.user(preference: SimplePreference(allow: .no)),
            contactPreference: SimplePreference(allow: .no)
        ),
        reactions: ContactUserPreference<SimplePreference>(
            enabled: FeatureEnabled(forUser: true, forContact: true),
            userPreference: ContactUserPref<SimplePreference>.user(preference: SimplePreference(allow: .yes)),
            contactPreference: SimplePreference(allow: .yes)
        ),
        voice: ContactUserPreference<SimplePreference>(
            enabled: FeatureEnabled(forUser: true, forContact: true),
            userPreference: ContactUserPref<SimplePreference>.user(preference: SimplePreference(allow: .yes)),
            contactPreference: SimplePreference(allow: .yes)
        ),
        files: ContactUserPreference<SimplePreference>(
            enabled: FeatureEnabled(forUser: true, forContact: true),
            userPreference: ContactUserPref<SimplePreference>.user(preference: SimplePreference(allow: .yes)),
            contactPreference: SimplePreference(allow: .yes)
        ),
        calls: ContactUserPreference<SimplePreference>(
            enabled: FeatureEnabled(forUser: true, forContact: true),
            userPreference: ContactUserPref<SimplePreference>.user(preference: SimplePreference(allow: .yes)),
            contactPreference: SimplePreference(allow: .yes)
        ),
        commands: nil
    )
}

public struct ContactUserPreference<P: Preference>: Decodable, Hashable {
    public var enabled: FeatureEnabled
    public var userPreference: ContactUserPref<P>
    public var contactPreference: P

    public init(enabled: FeatureEnabled, userPreference: ContactUserPref<P>, contactPreference: P) {
        self.enabled = enabled
        self.userPreference = userPreference
        self.contactPreference = contactPreference
    }
}

public struct FeatureEnabled: Decodable, Hashable {
    public var forUser: Bool
    public var forContact: Bool

    public init(forUser: Bool, forContact: Bool) {
        self.forUser = forUser
        self.forContact = forContact
    }

    public static func enabled(asymmetric: Bool, user: any Preference, contact: any Preference) -> FeatureEnabled {
        switch (user.allow, contact.allow) {
        case (.always, .no): return FeatureEnabled(forUser: false, forContact: asymmetric)
        case (.no, .always): return FeatureEnabled(forUser: asymmetric, forContact: false)
        case (_, .no): return FeatureEnabled(forUser: false, forContact: false)
        case (.no, _): return FeatureEnabled(forUser: false, forContact: false)
        default: return FeatureEnabled(forUser: true, forContact: true)
        }
    }

    public var text: String {
        (forUser && forContact) ? NSLocalizedString("enabled", comment: "enabled status")
        : forUser ? NSLocalizedString("enabled for you", comment: "enabled status")
        : forContact ? NSLocalizedString("enabled for contact", comment: "enabled status")
        : NSLocalizedString("off", comment: "enabled status")
    }

    public func iconColor(_ secondaryColor: Color) -> Color {
        forUser ? .green : forContact ? .yellow : secondaryColor
    }
}

public enum ContactUserPref<P: Preference>: Decodable, Hashable {
    case contact(preference: P) // contact override is set
    case user(preference: P) // global user default is used

    public var preference: P {
        switch self {
        case let .contact(preference): return preference
        case let .user(preference): return preference
        }
    }
}

public protocol Feature {
    var icon: String { get }
    var iconFilled: String { get }
    var iconScale: CGFloat { get }
    var hasParam: Bool { get }
    var hasRole: Bool { get }
    var text: String { get }
}

public enum ChatFeature: String, Decodable, Feature, Hashable {
    case timedMessages
    case fullDelete
    case reactions
    case voice
    case files
    case calls

    public var id: Self { self }

    public var asymmetric: Bool {
        switch self {
        case .timedMessages: return false
        default: return true
        }
    }

    public var hasParam: Bool {
        switch self {
        case .timedMessages: return true
        default: return false
        }
    }

    public var hasRole: Bool { false }

    public var text: String {
        switch self {
        case .timedMessages: return NSLocalizedString("Disappearing messages", comment: "chat feature")
        case .fullDelete: return NSLocalizedString("Delete for everyone", comment: "chat feature")
        case .reactions: return NSLocalizedString("Message reactions", comment: "chat feature")
        case .voice: return NSLocalizedString("Voice messages", comment: "chat feature")
        case .files: return NSLocalizedString("Files and media", comment: "chat feature")
        case .calls: return NSLocalizedString("Audio/video calls", comment: "chat feature")
        }
    }

    public var icon: String {
        switch self {
        case .timedMessages: return "stopwatch"
        case .fullDelete: return "trash.slash"
        case .reactions: return "face.smiling"
        case .voice: return "mic"
        case .files: return "doc"
        case .calls: return "phone"
        }
    }

    public var iconFilled: String {
        switch self {
        case .timedMessages: return "stopwatch.fill"
        case .fullDelete: return "trash.slash.fill"
        case .reactions: return "face.smiling.fill"
        case .voice: return "mic.fill"
        case .files: return "doc.fill"
        case .calls: return "phone.fill"
        }
    }

    public var iconScale: CGFloat {
        switch self {
        case .timedMessages: return 0.9
        default: return 1
        }
    }

    public func allowDescription(_ allowed: FeatureAllowed) -> LocalizedStringKey {
        switch self {
        case .timedMessages:
            switch allowed {
            case .always: return "Allow your contacts to send disappearing messages."
            case .yes: return "Allow disappearing messages only if your contact allows it to you."
            case .no: return "Prohibit sending disappearing messages."
            }
        case .fullDelete:
            switch allowed {
            case .always: return "Allow your contacts to irreversibly delete sent messages. (24 hours)"
            case .yes: return "Allow irreversible message deletion only if your contact allows it to you. (24 hours)"
            case .no: return "Contacts can mark messages for deletion; you will be able to view them."
            }
        case .reactions:
            switch allowed {
            case .always: return "Allow your contacts adding message reactions."
            case .yes: return "Allow message reactions only if your contact allows them."
            case .no: return "Prohibit message reactions."
            }
        case .voice:
            switch allowed {
            case .always: return "Allow your contacts to send voice messages."
            case .yes: return "Allow voice messages only if your contact allows them."
            case .no: return "Prohibit sending voice messages."
            }
        case .files:
            switch allowed {
            case .always: return "Allow your contacts to send files and media."
            case .yes: return "Allow files and media only if your contact allows them."
            case .no: return "Prohibit sending files and media."
            }
        case .calls:
            switch allowed {
            case .always: return "Allow your contacts to call you."
            case .yes: return "Allow calls only if your contact allows them."
            case .no: return "Prohibit audio/video calls."
            }
        }
    }

    public func enabledDescription(_ enabled: FeatureEnabled) -> LocalizedStringKey {
        switch self {
        case .timedMessages:
            return enabled.forUser && enabled.forContact
                    ? "Both you and your contact can send disappearing messages."
                    : enabled.forUser
                    ? "Only you can send disappearing messages."
                    : enabled.forContact
                    ? "Only your contact can send disappearing messages."
                    : "Disappearing messages are prohibited in this chat."
        case .fullDelete:
            return enabled.forUser && enabled.forContact
                    ? "Both you and your contact can irreversibly delete sent messages. (24 hours)"
                    : enabled.forUser
                    ? "Only you can irreversibly delete messages (your contact can mark them for deletion). (24 hours)"
                    : enabled.forContact
                    ? "Only your contact can irreversibly delete messages (you can mark them for deletion). (24 hours)"
                    : "Irreversible message deletion is prohibited in this chat."
        case .reactions:
            return enabled.forUser && enabled.forContact
                    ? "Both you and your contact can add message reactions."
                    : enabled.forUser
                    ? "Only you can add message reactions."
                    : enabled.forContact
                    ? "Only your contact can add message reactions."
                    : "Message reactions are prohibited in this chat."
        case .voice:
            return enabled.forUser && enabled.forContact
                    ? "Both you and your contact can send voice messages."
                    : enabled.forUser
                    ? "Only you can send voice messages."
                    : enabled.forContact
                    ? "Only your contact can send voice messages."
                    : "Voice messages are prohibited in this chat."
        case .files:
            return enabled.forUser && enabled.forContact
                    ? "Both you and your contact can send files and media."
                    : enabled.forUser
                    ? "Only you can send files and media."
                    : enabled.forContact
                    ? "Only your contact can send files and media."
                    : "Files and media are prohibited in this chat."
        case .calls:
            return enabled.forUser && enabled.forContact
                    ? "Both you and your contact can make calls."
                    : enabled.forUser
                    ? "Only you can make calls."
                    : enabled.forContact
                    ? "Only your contact can make calls."
                    : "Audio/video calls are prohibited."
        }
    }
}

public enum GroupFeature: String, Decodable, Feature, Hashable {
    case timedMessages
    case directMessages
    case fullDelete
    case reactions
    case voice
    case files
    case simplexLinks
    case reports
    case history
    case support
    case signMessages

    public var id: Self { self }

    public var hasParam: Bool {
        switch self {
        case .timedMessages: return true
        default: return false
        }
    }

    public var hasRole: Bool {
        switch self {
        case .timedMessages: false
        case .directMessages: true
        case .fullDelete: false
        case .reactions: false
        case .voice: true
        case .files: true
        case .simplexLinks: true
        case .reports: false
        case .history: false
        case .support: false
        case .signMessages: false
        }
    }

    public var text: String { text(isChannel: false) }

    public func text(isChannel: Bool) -> String {
        switch self {
        case .timedMessages: return NSLocalizedString("Disappearing messages", comment: "chat feature")
        case .directMessages: return NSLocalizedString("Direct messages", comment: "chat feature")
        case .fullDelete: return NSLocalizedString("Delete for everyone", comment: "chat feature")
        case .reactions: return NSLocalizedString("Message reactions", comment: "chat feature")
        case .voice: return NSLocalizedString("Voice messages", comment: "chat feature")
        case .files: return NSLocalizedString("Files and media", comment: "chat feature")
        case .simplexLinks: return NSLocalizedString("SimpleX links", comment: "chat feature")
        case .reports: return isChannel
            ? NSLocalizedString("Subscriber reports", comment: "chat feature")
            : NSLocalizedString("Member reports", comment: "chat feature")
        case .history: return NSLocalizedString("Visible history", comment: "chat feature")
        case .support: return NSLocalizedString("Chat with admins", comment: "chat feature")
        case .signMessages: return NSLocalizedString("Sign messages", comment: "chat feature")
        }
    }

    public var icon: String {
        switch self {
        case .timedMessages: return "stopwatch"
        case .directMessages: return "arrow.left.and.right.circle"
        case .fullDelete: return "trash.slash"
        case .reactions: return "face.smiling"
        case .voice: return "mic"
        case .files: return "doc"
        case .simplexLinks: return "link.circle"
        case .reports: return "flag"
        case .history: return "clock"
        case .support: return "questionmark.circle"
        case .signMessages: return "checkmark.seal"
        }
    }

    public var iconFilled: String {
        switch self {
        case .timedMessages: return "stopwatch.fill"
        case .directMessages: return "arrow.left.and.right.circle.fill"
        case .fullDelete: return "trash.slash.fill"
        case .reactions: return "face.smiling.fill"
        case .voice: return "mic.fill"
        case .files: return "doc.fill"
        case .simplexLinks: return "link.circle.fill"
        case .reports: return "flag.fill"
        case .history: return "clock.fill"
        case .support: return "questionmark.circle.fill"
        case .signMessages: return "checkmark.seal.fill"
        }
    }

    public var iconScale: CGFloat {
        switch self {
        case .timedMessages: return 0.9
        default: return 1
        }
    }

    public func enableDescription(_ enabled: GroupFeatureEnabled, _ canEdit: Bool, isChannel: Bool = false) -> LocalizedStringKey {
        if canEdit {
            switch self {
            case .timedMessages:
                switch enabled {
                case .on: return "Allow sending disappearing messages."
                case .off: return "Prohibit sending disappearing messages."
                }
            case .directMessages:
                switch enabled {
                case .on: return isChannel
                    ? "Allow sending direct messages to subscribers."
                    : "Allow sending direct messages to members."
                case .off: return isChannel
                    ? "Prohibit sending direct messages to subscribers."
                    : "Prohibit sending direct messages to members."
                }
            case .fullDelete:
                switch enabled {
                case .on: return "Allow to irreversibly delete sent messages. (24 hours)"
                case .off: return "Prohibit irreversible message deletion."
                }
            case .reactions:
                switch enabled {
                case .on: return "Allow message reactions."
                case .off: return "Prohibit messages reactions."
                }
            case .voice:
                switch enabled {
                case .on: return "Allow to send voice messages."
                case .off: return "Prohibit sending voice messages."
                }
            case .files:
                switch enabled {
                case .on: return "Allow to send files and media."
                case .off: return "Prohibit sending files and media."
                }
            case .simplexLinks:
                switch enabled {
                case .on: return "Allow to send SimpleX links."
                case .off: return "Prohibit sending SimpleX links."
                }
            case .reports:
                switch enabled {
                case .on: return "Allow to report messsages to moderators."
                case .off: return "Prohibit reporting messages to moderators."
                }
            case .history:
                switch enabled {
                case .on: return isChannel
                    ? "Send up to 100 last messages to new subscribers."
                    : "Send up to 100 last messages to new members."
                case .off: return isChannel
                    ? "Do not send history to new subscribers."
                    : "Do not send history to new members."
                }
            case .support:
                switch enabled {
                case .on: return isChannel
                    ? "Allow subscribers to chat with admins."
                    : "Allow members to chat with admins."
                case .off: return "Prohibit chats with admins."
                }
            case .signMessages:
                switch enabled {
                case .on: return "Require signing messages."
                case .off: return "Do not require signing messages."
                }
            }
        } else {
            switch self {
            case .timedMessages:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can send disappearing messages."
                    : "Members can send disappearing messages."
                case .off: return "Disappearing messages are prohibited."
                }
            case .directMessages:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can send direct messages."
                    : "Members can send direct messages."
                case .off: return isChannel
                    ? "Direct messages between subscribers are prohibited."
                    : "Direct messages between members are prohibited."
                }
            case .fullDelete:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can irreversibly delete sent messages. (24 hours)"
                    : "Members can irreversibly delete sent messages. (24 hours)"
                case .off: return "Irreversible message deletion is prohibited."
                }
            case .reactions:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can add message reactions."
                    : "Members can add message reactions."
                case .off: return "Message reactions are prohibited."
                }
            case .voice:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can send voice messages."
                    : "Members can send voice messages."
                case .off: return "Voice messages are prohibited."
                }
            case .files:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can send files and media."
                    : "Members can send files and media."
                case .off: return "Files and media are prohibited."
                }
            case .simplexLinks:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can send SimpleX links."
                    : "Members can send SimpleX links."
                case .off: return "SimpleX links are prohibited."
                }
            case .reports:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can report messsages to moderators."
                    : "Members can report messsages to moderators."
                case .off: return "Reporting messages to moderators is prohibited."
                }
            case .history:
                switch enabled {
                case .on: return isChannel
                    ? "Up to 100 last messages are sent to new subscribers."
                    : "Up to 100 last messages are sent to new members."
                case .off: return isChannel
                    ? "History is not sent to new subscribers."
                    : "History is not sent to new members."
                }
            case .support:
                switch enabled {
                case .on: return isChannel
                    ? "Subscribers can chat with admins."
                    : "Members can chat with admins."
                case .off: return "Chats with admins are prohibited."
                }
            case .signMessages:
                switch enabled {
                case .on: return "Message signing is required."
                case .off: return "Message signing is not required."
                }
            }
        }
    }
}

public enum ContactFeatureAllowed: Identifiable, Hashable {
    case userDefault(FeatureAllowed)
    case always
    case yes
    case no

    public static func values(_ def: FeatureAllowed) -> [ContactFeatureAllowed] {
        [.userDefault(def) , .always, .yes, .no]
    }

    public var id: Self { self }

    public var allowed: FeatureAllowed {
        switch self {
        case let .userDefault(def): return def
        case .always: return .always
        case .yes: return .yes
        case .no: return .no
        }
    }

    public var text: String {
        switch self {
        case let .userDefault(def): return String.localizedStringWithFormat(NSLocalizedString("default (%@)", comment: "pref value"), def.text)
        case .always: return NSLocalizedString("always", comment: "pref value")
        case .yes: return NSLocalizedString("yes", comment: "pref value")
        case .no: return NSLocalizedString("no", comment: "pref value")
        }
    }
}

public struct ContactFeaturesAllowed: Equatable, Hashable {
    public var timedMessagesAllowed: Bool
    public var timedMessagesTTL: Int?
    public var fullDelete: ContactFeatureAllowed
    public var reactions: ContactFeatureAllowed
    public var voice: ContactFeatureAllowed
    public var files: ContactFeatureAllowed
    public var calls: ContactFeatureAllowed
    public var commands: [ChatBotCommand]?

    public init(
        timedMessagesAllowed: Bool,
        timedMessagesTTL: Int?,
        fullDelete: ContactFeatureAllowed,
        reactions: ContactFeatureAllowed,
        voice: ContactFeatureAllowed,
        files: ContactFeatureAllowed,
        calls: ContactFeatureAllowed,
        commands: [ChatBotCommand]?
    ) {
        self.timedMessagesAllowed = timedMessagesAllowed
        self.timedMessagesTTL = timedMessagesTTL
        self.fullDelete = fullDelete
        self.reactions = reactions
        self.voice = voice
        self.files = files
        self.calls = calls
        self.commands = commands
    }

    public static let sampleData = ContactFeaturesAllowed(
        timedMessagesAllowed: true,
        timedMessagesTTL: nil,
        fullDelete: ContactFeatureAllowed.userDefault(.no),
        reactions: ContactFeatureAllowed.userDefault(.yes),
        voice: ContactFeatureAllowed.userDefault(.yes),
        files: ContactFeatureAllowed.userDefault(.always),
        calls: ContactFeatureAllowed.userDefault(.yes),
        commands: nil
    )
}

public func contactUserPrefsToFeaturesAllowed(_ contactUserPreferences: ContactUserPreferences) -> ContactFeaturesAllowed {
    let pref = contactUserPreferences.timedMessages.userPreference
    let allow = pref.preference.allow
    return ContactFeaturesAllowed(
        timedMessagesAllowed: allow == .yes || allow == .always,
        timedMessagesTTL: pref.preference.ttl,
        fullDelete: contactUserPrefToFeatureAllowed(contactUserPreferences.fullDelete),
        reactions: contactUserPrefToFeatureAllowed(contactUserPreferences.reactions),
        voice: contactUserPrefToFeatureAllowed(contactUserPreferences.voice),
        files: contactUserPrefToFeatureAllowed(contactUserPreferences.files),
        calls: contactUserPrefToFeatureAllowed(contactUserPreferences.calls),
        commands: contactUserPreferences.commands
    )
}

public func contactUserPrefToFeatureAllowed(_ contactUserPreference: ContactUserPreference<SimplePreference>) -> ContactFeatureAllowed {
    switch contactUserPreference.userPreference {
    case let .user(preference): return .userDefault(preference.allow)
    case let .contact(preference):
        switch preference.allow {
        case .always: return .always
        case .yes: return .yes
        case .no: return .no
        }
    }
}

public func contactFeaturesAllowedToPrefs(_ contactFeaturesAllowed: ContactFeaturesAllowed) -> Preferences {
    Preferences(
        timedMessages: TimedMessagesPreference(allow: contactFeaturesAllowed.timedMessagesAllowed ? .yes : .no, ttl: contactFeaturesAllowed.timedMessagesTTL),
        fullDelete: contactFeatureAllowedToPref(contactFeaturesAllowed.fullDelete),
        reactions: contactFeatureAllowedToPref(contactFeaturesAllowed.reactions),
        voice: contactFeatureAllowedToPref(contactFeaturesAllowed.voice),
        files: contactFeatureAllowedToPref(contactFeaturesAllowed.files),
        calls: contactFeatureAllowedToPref(contactFeaturesAllowed.calls),
        commands: contactFeaturesAllowed.commands
    )
}

public func contactFeatureAllowedToPref(_ contactFeatureAllowed: ContactFeatureAllowed) -> SimplePreference? {
    switch contactFeatureAllowed {
    case .userDefault: return nil
    case .always: return SimplePreference(allow: .always)
    case .yes: return SimplePreference(allow: .yes)
    case .no: return SimplePreference(allow: .no)
    }
}

public enum FeatureAllowed: String, Codable, Identifiable, Hashable {
    case always
    case yes
    case no

    public static var values: [FeatureAllowed] { [.always, .yes, .no] }

    public var id: Self { self }

    public var text: String {
        switch self {
        case .always: return NSLocalizedString("always", comment: "pref value")
        case .yes: return NSLocalizedString("yes", comment: "pref value")
        case .no: return NSLocalizedString("no", comment: "pref value")
        }
    }
}

public struct FullGroupPreferences: Decodable, Equatable, Hashable {
    public var timedMessages: TimedMessagesGroupPreference
    public var directMessages: RoleGroupPreference
    public var fullDelete: GroupPreference
    public var reactions: GroupPreference
    public var voice: RoleGroupPreference
    public var files: RoleGroupPreference
    public var simplexLinks: RoleGroupPreference
    public var reports: GroupPreference
    public var history: GroupPreference
    public var support: GroupPreference
    public var signMessages: GroupPreference
    public var msgPriority: RoleGroupPreference?
    public var commands: [ChatBotCommand]

    public init(
        timedMessages: TimedMessagesGroupPreference,
        directMessages: RoleGroupPreference,
        fullDelete: GroupPreference,
        reactions: GroupPreference,
        voice: RoleGroupPreference,
        files: RoleGroupPreference,
        simplexLinks: RoleGroupPreference,
        reports: GroupPreference,
        history: GroupPreference,
        support: GroupPreference,
        signMessages: GroupPreference,
        msgPriority: RoleGroupPreference? = nil,
        commands: [ChatBotCommand]
    ) {
        self.timedMessages = timedMessages
        self.directMessages = directMessages
        self.fullDelete = fullDelete
        self.reactions = reactions
        self.voice = voice
        self.files = files
        self.simplexLinks = simplexLinks
        self.reports = reports
        self.history = history
        self.support = support
        self.signMessages = signMessages
        self.msgPriority = msgPriority
        self.commands = commands
    }

    public static let sampleData = FullGroupPreferences(
        timedMessages: TimedMessagesGroupPreference(enable: .off),
        directMessages: RoleGroupPreference(enable: .off, role: nil),
        fullDelete: GroupPreference(enable: .off),
        reactions: GroupPreference(enable: .on),
        voice: RoleGroupPreference(enable: .on, role: nil),
        files: RoleGroupPreference(enable: .on, role: nil),
        simplexLinks: RoleGroupPreference(enable: .on, role: nil),
        reports: GroupPreference(enable: .on),
        history: GroupPreference(enable: .on),
        support: GroupPreference(enable: .on),
        signMessages: GroupPreference(enable: .off),
        commands: []
    )
}

public struct GroupPreferences: Codable, Hashable {
    public var timedMessages: TimedMessagesGroupPreference?
    public var directMessages: RoleGroupPreference?
    public var fullDelete: GroupPreference?
    public var reactions: GroupPreference?
    public var voice: RoleGroupPreference?
    public var files: RoleGroupPreference?
    public var simplexLinks: RoleGroupPreference?
    public var reports: GroupPreference?
    public var history: GroupPreference?
    public var support: GroupPreference?
    public var signMessages: GroupPreference?
    public var msgPriority: RoleGroupPreference?
    public var commands: [ChatBotCommand]?

    public init(
        timedMessages: TimedMessagesGroupPreference? = nil,
        directMessages: RoleGroupPreference? = nil,
        fullDelete: GroupPreference? = nil,
        reactions: GroupPreference? = nil,
        voice: RoleGroupPreference? = nil,
        files: RoleGroupPreference? = nil,
        simplexLinks: RoleGroupPreference? = nil,
        reports: GroupPreference? = nil,
        history: GroupPreference? = nil,
        support: GroupPreference? = nil,
        signMessages: GroupPreference? = nil,
        msgPriority: RoleGroupPreference? = nil,
        commands: [ChatBotCommand]? = nil
    ) {
        self.timedMessages = timedMessages
        self.directMessages = directMessages
        self.fullDelete = fullDelete
        self.reactions = reactions
        self.voice = voice
        self.files = files
        self.simplexLinks = simplexLinks
        self.reports = reports
        self.history = history
        self.support = support
        self.signMessages = signMessages
        self.msgPriority = msgPriority
        self.commands = commands
    }

    public static let sampleData = GroupPreferences(
        timedMessages: TimedMessagesGroupPreference(enable: .off),
        directMessages: RoleGroupPreference(enable: .off, role: nil),
        fullDelete: GroupPreference(enable: .off),
        reactions: GroupPreference(enable: .on),
        voice: RoleGroupPreference(enable: .on, role: nil),
        files: RoleGroupPreference(enable: .on, role: nil),
        simplexLinks: RoleGroupPreference(enable: .on, role: nil),
        reports: GroupPreference(enable: .on),
        history: GroupPreference(enable: .on),
        support: GroupPreference(enable: .on),
        commands: nil
    )
}

public func toGroupPreferences(_ fullPreferences: FullGroupPreferences) -> GroupPreferences {
    GroupPreferences(
        timedMessages: fullPreferences.timedMessages,
        directMessages: fullPreferences.directMessages,
        fullDelete: fullPreferences.fullDelete,
        reactions: fullPreferences.reactions,
        voice: fullPreferences.voice,
        files: fullPreferences.files,
        simplexLinks: fullPreferences.simplexLinks,
        reports: fullPreferences.reports,
        history: fullPreferences.history,
        support: fullPreferences.support,
        signMessages: fullPreferences.signMessages,
        msgPriority: fullPreferences.msgPriority,
        commands: fullPreferences.commands
    )
}

public struct GroupPreference: Codable, Equatable, Hashable {
    public var enable: GroupFeatureEnabled
    public var role: GroupMemberRole?

    public var on: Bool {
        enable == .on
    }

    public func enabled(_ role: GroupMemberRole?, for m: GroupMember?) -> GroupFeatureEnabled {
        switch enable {
        case .off: .off
        case .on:
            if let role, let m {
                m.memberRole >= role ? .on : .off
            } else {
                .on
            }
        }
    }

    public init(enable: GroupFeatureEnabled, role: GroupMemberRole? = nil) {
        self.enable = enable
        self.role = role
    }
}

public struct RoleGroupPreference: Codable, Equatable, Hashable {
    public var enable: GroupFeatureEnabled
    public var role: GroupMemberRole?

    public func on(for m: GroupMember) -> Bool {
        enable == .on && m.memberRole >= (role ?? .observer)
    }

    public init(enable: GroupFeatureEnabled, role: GroupMemberRole?) {
        self.enable = enable
        self.role = role
    }
}

public struct TimedMessagesGroupPreference: Codable, Equatable, Hashable {
    public var enable: GroupFeatureEnabled
    public var ttl: Int?

    public var on: Bool {
        enable == .on
    }

    public init(enable: GroupFeatureEnabled, ttl: Int? = nil) {
        self.enable = enable
        self.ttl = ttl
    }
}

public enum GroupFeatureEnabled: String, Codable, Identifiable, Hashable {
    case on
    case off

    public static var values: [GroupFeatureEnabled] { [.on, .off] }

    public var id: Self { self }

    public var text: String {
        switch self {
        case .on: return NSLocalizedString("on", comment: "group pref value")
        case .off: return NSLocalizedString("off", comment: "group pref value")
        }
    }

    public func iconColor(_ secondaryColor: Color) -> Color {
        switch self {
        case .on: return .green
        case .off: return secondaryColor
        }
    }
}

// Spec: spec/state.md#ChatInfo
public enum ChatInfo: Identifiable, Decodable, NamedChat, Hashable {
    case direct(contact: Contact)
    case group(groupInfo: GroupInfo, groupChatScope: GroupChatScopeInfo?)
    case local(noteFolder: NoteFolder)
    case contactRequest(contactRequest: UserContactRequest)
    case contactConnection(contactConnection: PendingContactConnection)
    case invalidJSON(json: Data?)

    private static let invalidChatName = NSLocalizedString("invalid chat", comment: "invalid chat data")

    static let privateNotesChatName = NSLocalizedString("Private notes", comment: "name of notes to self")

    public var localDisplayName: String {
        get {
            switch self {
            case let .direct(contact): return contact.localDisplayName
            case let .group(groupInfo, _): return groupInfo.localDisplayName
            case .local: return ""
            case let .contactRequest(contactRequest): return contactRequest.localDisplayName
            case let .contactConnection(contactConnection): return contactConnection.localDisplayName
            case .invalidJSON: return ChatInfo.invalidChatName
            }
        }
    }

    // the badge shown for a chat's name: an active contact's or a contact request's (groups have none)
    public var nameBadge: LocalBadge? {
        get {
            switch self {
            case let .direct(contact): return contact.active ? contact.profile.localBadge : nil
            case let .contactRequest(contactRequest): return contactRequest.profile.localBadge
            default: return nil
            }
        }
    }

    public var displayName: String {
        get {
            switch self {
            case let .direct(contact): return contact.displayName
            case let .group(groupInfo, _): return groupInfo.displayName
            case .local: return ChatInfo.privateNotesChatName
            case let .contactRequest(contactRequest): return contactRequest.displayName
            case let .contactConnection(contactConnection): return contactConnection.displayName
            case .invalidJSON: return ChatInfo.invalidChatName
            }
        }
    }

    public var fullName: String {
        get {
            switch self {
            case let .direct(contact): return contact.fullName
            case let .group(groupInfo, _): return groupInfo.fullName
            case .local: return ""
            case let .contactRequest(contactRequest): return contactRequest.fullName
            case let .contactConnection(contactConnection): return contactConnection.fullName
            case .invalidJSON: return ChatInfo.invalidChatName
            }
        }
    }

    public var shortDescr: String? {
        switch self {
        case let .direct(contact): contact.profile.shortDescr
        case let .group(groupInfo, _): groupInfo.groupProfile.shortDescr
        case .local: nil
        case let .contactRequest(contactRequest): contactRequest.profile.shortDescr
        case let .contactConnection(contactConnection): nil
        case .invalidJSON: nil
        }
    }

    public var profileDescription: String? {
        switch self {
        case let .direct(contact): contact.profile.description
        case let .group(groupInfo, _): groupInfo.profileDescription
        case .local: nil
        case let .contactRequest(contactRequest): contactRequest.profile.description
        case .contactConnection: nil
        case .invalidJSON: nil
        }
    }

    public var image: String? {
        get {
            switch self {
            case let .direct(contact): return contact.image
            case let .group(groupInfo, _): return groupInfo.image
            case .local: return nil
            case let .contactRequest(contactRequest): return contactRequest.image
            case let .contactConnection(contactConnection): return contactConnection.image
            case .invalidJSON: return nil
            }
        }
    }

    public var localAlias: String {
        get {
            switch self {
            case let .direct(contact): return contact.localAlias
            case let .group(groupInfo, _): return groupInfo.localAlias
            case .local: return ""
            case let .contactRequest(contactRequest): return contactRequest.localAlias
            case let .contactConnection(contactConnection): return contactConnection.localAlias
            case .invalidJSON: return ""
            }
        }
    }

    public var id: ChatId {
        get {
            switch self {
            case let .direct(contact): return contact.id
            case let .group(groupInfo, _): return groupInfo.id
            case let .local(noteFolder): return noteFolder.id
            case let .contactRequest(contactRequest): return contactRequest.id
            case let .contactConnection(contactConnection): return contactConnection.id
            case .invalidJSON: return ""
            }
        }
    }

    public var chatType: ChatType {
        get {
            switch self {
            case .direct: return .direct
            case .group: return .group
            case .local: return .local
            case .contactRequest: return .contactRequest
            case .contactConnection: return .contactConnection
            case .invalidJSON: return .direct
            }
        }
    }

    public var apiId: Int64 {
        get {
            switch self {
            case let .direct(contact): return contact.apiId
            case let .group(groupInfo, _): return groupInfo.apiId
            case let .local(noteFolder): return noteFolder.apiId
            case let .contactRequest(contactRequest): return contactRequest.apiId
            case let .contactConnection(contactConnection): return contactConnection.apiId
            case .invalidJSON: return 0
            }
        }
    }

    public var ready: Bool {
        get {
            switch self {
            case let .direct(contact): return contact.ready
            case let .group(groupInfo, _): return groupInfo.ready
            case let .local(noteFolder): return noteFolder.ready
            case let .contactRequest(contactRequest): return contactRequest.ready
            case let .contactConnection(contactConnection): return contactConnection.ready
            case .invalidJSON: return false
            }
        }
    }

    public var sndReady: Bool {
        switch self {
        case let .direct(contact): contact.sndReady
        case let .group(groupInfo, groupScope):
            groupInfo.membership.memberActive
                && (groupScope != nil || (!groupInfo.membership.memberPending && groupInfo.membership.memberRole != .observer))
        case .local: true
        case .contactRequest: false
        case .contactConnection: false
        case .invalidJSON: false
        }
    }

    public var chatDeleted: Bool {
        get {
            switch self {
            case let .direct(contact): return contact.chatDeleted
            default: return false
            }
        }
    }

    public var nextConnect: Bool {
        get {
            switch self {
            case let .direct(contact): return contact.sendMsgToConnect
            case let .group(groupInfo, _): return groupInfo.nextConnectPrepared
            default: return false
            }
        }
    }

    public var nextConnectPrepared: Bool {
        get {
            switch self {
            case let .direct(contact): return contact.nextConnectPrepared
            case let .group(groupInfo, _): return groupInfo.nextConnectPrepared
            default: return false
            }
        }
    }

    public var profileChangeProhibited: Bool {
        get {
            switch self {
            case let .direct(contact): return contact.profileChangeProhibited
            case let .group(groupInfo, _): return groupInfo.profileChangeProhibited
            default: return false
            }
        }
    }

    public func userCantSendReason(allRelaysBroken: Bool = false) -> (composeLabel: LocalizedStringKey, alertMessage: LocalizedStringKey?)? {
            switch self {
            case let .direct(contact):
                if contact.sendMsgToConnect { return nil }
                if contact.nextAcceptContactRequest { return ("can't send messages", nil) }
                if !contact.active { return ("contact deleted", nil) }
                if !contact.sndReady { return (contact.preparedContact?.uiConnLinkType == .con ? "request is sent" : "contact not ready", nil) }
                if contact.activeConn?.connectionStats?.ratchetSyncSendProhibited ?? false { return ("not synchronized", nil) }
                if contact.activeConn?.connDisabled ?? true { return ("contact disabled", nil) }
                return nil
            case let .group(groupInfo, groupChatScope):
                if groupInfo.membership.memberActive {
                    switch(groupChatScope) {
                    case .none:
                        if groupInfo.membership.memberPending { return ("reviewed by admins", "Please contact group admin.") }
                        if groupInfo.membership.memberRole == .observer {
                            return groupInfo.useRelays ? ("you are subscriber", nil) : ("you are observer", "Please contact group admin.")
                        }
                        if allRelaysBroken && groupInfo.useRelays { return ("can't broadcast", nil) }
                        return nil
                    case let .some(.memberSupport(groupMember_: .some(supportMember))):
                        if supportMember.versionRange.maxVersion < GROUP_KNOCKING_VERSION && !supportMember.memberPending {
                            return ("member has old version", nil)
                        }
                        return nil
                    case .some(.memberSupport(groupMember_: .none)):
                        return nil
                    case .some(.reports):
                        return ("can't send messages", nil)
                    }
                } else if groupInfo.nextConnectPrepared {
                    return nil
                } else {
                    switch groupInfo.membership.memberStatus {
                    case .memRejected: return ("request to join rejected", nil)
                    case .memGroupDeleted: return ("group is deleted", nil)
                    case .memRemoved: return ("removed from group", nil)
                    case .memLeft: return ("you left", nil)
                    default: return ("can't send messages", nil)
                    }
                }
            case .local:
                return nil
            case .contactRequest:
                return ("can't send messages", nil)
            case .contactConnection:
                return ("can't send messages", nil)
            case .invalidJSON:
                return ("can't send messages", nil)
            }
    }

    public var sendMsgEnabled: Bool { userCantSendReason() == nil }

    public var incognito: Bool {
        get {
            switch self {
            case let .direct(contact): return contact.contactConnIncognito
            case let .group(groupInfo, _): return groupInfo.membership.memberIncognito
            case .local: return false
            case .contactRequest: return false
            case let .contactConnection(contactConnection): return contactConnection.incognito
            case .invalidJSON: return false
            }
        }
    }

    public var contact: Contact? {
        switch self {
        case let .direct(contact): return contact
        default: return nil
        }
    }

    public var contactCard: Bool {
        switch self {
        case let .direct(contact): contact.isContactCard
        default: false
        }
    }

    public var groupInfo: GroupInfo? {
        switch self {
        case let .group(groupInfo, _): return groupInfo
        default: return nil
        }
    }

    public var isChannel: Bool {
        groupInfo?.useRelays == true
    }

    // this works for features that are common for contacts and groups
    public func featureEnabled(_ feature: ChatFeature) -> Bool {
        switch self {
        case let .direct(contact):
            let cups = contact.mergedPreferences
            switch feature {
            case .timedMessages: return cups.timedMessages.enabled.forUser
            case .fullDelete: return cups.fullDelete.enabled.forUser
            case .reactions: return cups.reactions.enabled.forUser
            case .voice: return cups.voice.enabled.forUser
            case .files: return cups.files.enabled.forUser
            case .calls: return cups.calls.enabled.forUser
            }
        case let .group(groupInfo, _):
            let prefs = groupInfo.fullGroupPreferences
            switch feature {
            case .timedMessages: return prefs.timedMessages.on
            case .fullDelete: return prefs.fullDelete.on
            case .reactions: return prefs.reactions.on
            case .voice: return prefs.voice.on(for: groupInfo.membership)
            case .files: return prefs.files.on(for: groupInfo.membership)
            case .calls: return false
            }
        case .local:
            switch feature {
            case .timedMessages: return false
            case .fullDelete: return false
            case .reactions: return false
            case .voice: return true
            case .files: return true
            case .calls: return false
            }
        default: return false
        }
    }

    public var timedMessagesTTL: Int? {
        switch self {
        case let .direct(contact):
            let pref = contact.mergedPreferences.timedMessages
            return pref.enabled.forUser ? pref.userPreference.preference.ttl : nil
        case let .group(groupInfo, _):
            let pref = groupInfo.fullGroupPreferences.timedMessages
            return pref.on ? pref.ttl : nil
        default:
            return nil
        }
    }

    public enum ShowEnableVoiceMessagesAlert: Hashable {
        case userEnable
        case askContact
        case groupOwnerCan
        case other
    }

    public var showEnableVoiceMessagesAlert: ShowEnableVoiceMessagesAlert {
        switch self {
        case let .direct(contact):
            if contact.mergedPreferences.voice.userPreference.preference.allow == .no {
                return .userEnable
            } else if contact.mergedPreferences.voice.contactPreference.allow == .no {
                return .askContact
            } else {
                return .other
            }
        case let .group(groupInfo, _):
            if !groupInfo.fullGroupPreferences.voice.on(for: groupInfo.membership) {
                return .groupOwnerCan
            } else {
                return .other
            }
        default:
            return .other
        }
    }

    public enum ShowEnableCallsAlert: Hashable {
        case userEnable
        case askContact
        case other
    }

    public var showEnableCallsAlert: ShowEnableCallsAlert {
        switch self {
        case let .direct(contact):
            if contact.mergedPreferences.calls.userPreference.preference.allow == .no {
                return .userEnable
            } else if contact.mergedPreferences.calls.contactPreference.allow == .no {
                return .askContact
            } else {
                return .other
            }
        default:
            return .other
        }
    }

    public func groupChatScope() -> GroupChatScope? {
        switch self {
        case let .group(_, groupChatScope): groupChatScope?.toChatScope()
        default: nil
        }
    }

    public var sendAsGroup: Bool {
        if let g = groupInfo, g.useRelays && g.membership.memberRole >= .owner {
            switch groupChatScope() {
            case .none: true
            case .memberSupport: false
            case .reports: false
            }
        } else {
            false
        }
    }

    public func ntfsEnabled(chatItem: ChatItem) -> Bool {
        ntfsEnabled(chatItem.meta.userMention)
    }

    public func ntfsEnabled(_ userMention: Bool) -> Bool {
        switch self.chatSettings?.enableNtfs {
        case .all: true
        case .mentions: userMention
        default: false
        }
    }

    private var silentNotCounted: Bool {
        chatSettings?.enableNtfs == .all
    }

    public func countedForUser(_ chatItem: ChatItem) -> Bool {
        chatItem.isRcvNew && !(chatItem.meta.silent && silentNotCounted)
    }

    public func countedForUser(unreadCount: Int, unreadSilent: Int) -> Int {
        silentNotCounted ? unreadCount - unreadSilent : unreadCount
    }

    public var chatSettings: ChatSettings? {
        switch self {
        case let .direct(contact): return contact.chatSettings
        case let .group(groupInfo, _): return groupInfo.chatSettings
        default: return nil
        }
    }

    public var nextNtfMode: MsgFilter? {
        self.chatSettings?.enableNtfs.nextMode(mentions: hasMentions)
    }

    public var hasMentions: Bool {
        if case .group = self { true } else { false }
    }

    public var useCommands: Bool {
        switch self {
        case let .direct(c): c.isBot
        case let .group(g, _): (g.groupProfile.groupPreferences?.commands?.count ?? 0) > 0
        default: false
        }
    }

    public var menuCommands: [ChatBotCommand] {
        switch self {
        case let .direct(c): c.isBot ? c.profile.preferences?.commands ?? [] : []
        case let .group(g, _): g.groupProfile.groupPreferences?.commands ?? []
        default: []
        }
    }

    public var chatTags: [Int64]? {
        switch self {
        case let .direct(contact): return contact.chatTags
        case let .group(groupInfo, _): return groupInfo.chatTags
        default: return nil
        }
    }

    public var chatLayout: ChatLayout? {
        switch self {
        case let .direct(contact): contact.chatLayout
        case let .group(groupInfo, _): groupInfo.groupProfile.chatLayout
        default: nil
        }
    }

    public var uiThemes: ThemeModeOverrides? {
        switch self {
        case let .direct(contact): contact.uiThemes
        case let .group(groupInfo, _): groupInfo.uiThemes
        default: nil
        }
    }

    public func defaultChatLayout(_ profileLayout: ChatLayout) -> ChatLayout {
        chatLayout?.known ?? profileLayout
    }

    public func activeChatLayout(_ profileLayout: ChatLayout) -> ChatLayout {
        uiThemes?.chatLayout?.known ?? defaultChatLayout(profileLayout)
    }

    public var chatTs: Date {
        switch self {
        case let .direct(contact): return contact.chatTs ?? contact.updatedAt
        case let .group(groupInfo, _): return groupInfo.chatTs ?? groupInfo.updatedAt
        case let .local(noteFolder): return noteFolder.chatTs
        case let .contactRequest(contactRequest): return contactRequest.updatedAt
        case let .contactConnection(contactConnection): return contactConnection.updatedAt
        case .invalidJSON: return .now
        }
    }

    public func ttl(_ globalTTL: ChatItemTTL) -> ChatTTL {
        switch self {
        case let .direct(contact):
            return if let ciTTL = contact.chatItemTTL {
                ChatTTL.chat(ChatItemTTL(ciTTL))
            } else {
                ChatTTL.userDefault(globalTTL)
            }
        case let .group(groupInfo, _):
            return if let ciTTL = groupInfo.chatItemTTL {
                ChatTTL.chat(ChatItemTTL(ciTTL))
            } else {
                ChatTTL.userDefault(globalTTL)
            }
        default: return ChatTTL.userDefault(globalTTL)
        }
    }

    public struct SampleData: Hashable {
        public var direct: ChatInfo
        public var group: ChatInfo
        public var local: ChatInfo
        public var contactRequest: ChatInfo
        public var contactConnection: ChatInfo
    }

    public static var sampleData: ChatInfo.SampleData = SampleData(
        direct: ChatInfo.direct(contact: Contact.sampleData),
        group: ChatInfo.group(groupInfo: GroupInfo.sampleData, groupChatScope: nil),
        local: ChatInfo.local(noteFolder: NoteFolder.sampleData),
        contactRequest: ChatInfo.contactRequest(contactRequest: UserContactRequest.sampleData),
        contactConnection: ChatInfo.contactConnection(contactConnection: PendingContactConnection.getSampleData())
    )
}

public struct ChatData: Decodable, Identifiable, Hashable, ChatLike {
    public var chatInfo: ChatInfo
    public var chatItems: [ChatItem]
    public var chatStats: ChatStats

    public var id: ChatId { get { chatInfo.id } }

    public init(chatInfo: ChatInfo, chatItems: [ChatItem], chatStats: ChatStats = ChatStats()) {
        self.chatInfo = chatInfo
        self.chatItems = chatItems
        self.chatStats = chatStats
    }

    public static func invalidJSON(_ json: Data?) -> ChatData {
        ChatData(
            chatInfo: .invalidJSON(json: json),
            chatItems: [],
            chatStats: ChatStats()
        )
    }
}

// Spec: spec/state.md#ChatStats
public struct ChatStats: Decodable, Hashable {
    public init(
        unreadCount: Int = 0,
        unreadMentions: Int = 0,
        unreadSilent: Int = 0,
        unreadHighPriority: Int = 0,
        reportsCount: Int = 0,
        minUnreadItemId: Int64 = 0,
        unreadChat: Bool = false
    ) {
        self.unreadCount = unreadCount
        self.unreadMentions = unreadMentions
        self.unreadSilent = unreadSilent
        self.unreadHighPriority = unreadHighPriority
        self.reportsCount = reportsCount
        self.minUnreadItemId = minUnreadItemId
        self.unreadChat = unreadChat
    }

    public var unreadCount: Int = 0
    public var unreadMentions: Int = 0
    public var unreadSilent: Int = 0
    public var unreadHighPriority: Int = 0
    // actual only via getChats() and getChat(.initial), otherwise, zero
    public var reportsCount: Int = 0
    public var minUnreadItemId: Int64 = 0
    // actual only via getChats(), otherwise, false
    public var unreadChat: Bool = false

    public var allUnreadSilent: Bool { unreadCount > 0 && unreadCount == unreadSilent }
}

public enum GroupChatScope: Decodable {
    case memberSupport(groupMemberId_: Int64?)
    case reports // surrogate scope used for matching new items to opened Reports "chat scope" in UI, this type is not present in backend
}

public func sameChatScope(_ scope1: GroupChatScope, _ scope2: GroupChatScope) -> Bool {
    return switch (scope1, scope2) {
    case let (.memberSupport(groupMemberId1_), .memberSupport(groupMemberId2_)):
        groupMemberId1_ == groupMemberId2_
    case (.reports, .reports):
        true
    case (.reports, .memberSupport):
        false
    case (.memberSupport(groupMemberId_: let groupMemberId_), .reports):
        false
    }
}

public func draftChatId(_ chatId: ChatId?, _ scope: GroupChatScope?) -> ChatId? {
    guard let chatId, let scope else { return chatId }
    return switch scope {
    case let .memberSupport(groupMemberId_): "\(chatId) support:\(groupMemberId_?.description ?? "")"
    case .reports: "\(chatId) reports"
    }
}

public enum GroupChatScopeInfo: Decodable, Hashable {
    case memberSupport(groupMember_: GroupMember?)
    case reports // surrogate scope used for matching new items to opened Reports "chat scope" in UI, this type is not present in backend

    public func toChatScope() -> GroupChatScope {
        return switch self {
        case let .memberSupport(groupMember_):
            if let groupMember = groupMember_ {
                .memberSupport(groupMemberId_: groupMember.groupMemberId)
            } else {
                .memberSupport(groupMemberId_: nil)
            }
        case .reports: .reports
        }
    }
}

public struct Contact: Identifiable, Decodable, NamedChat, Hashable {
    public var contactId: Int64
    var localDisplayName: ContactName
    public var profile: LocalProfile
    public var activeConn: Connection?
    public var viaGroup: Int64?
    public var contactUsed: Bool
    public var contactStatus: ContactStatus
    public var chatSettings: ChatSettings
    public var userPreferences: Preferences
    public var mergedPreferences: ContactUserPreferences
    var createdAt: Date
    var updatedAt: Date
    var chatTs: Date?
    public var preparedContact: PreparedContact?
    public var contactRequestId: Int64?
    public var contactGroupMemberId: Int64?
    var contactGrpInvSent: Bool
    public var groupDirectInv: GroupDirectInvitation?
    public var chatTags: [Int64]
    public var chatItemTTL: Int64?
    public var uiThemes: ThemeModeOverrides?
    public var chatLayout: ChatLayout?
    public var chatDeleted: Bool

    public var id: ChatId { get { "@\(contactId)" } }
    public var apiId: Int64 { get { contactId } }
    public var ready: Bool { get { activeConn?.connStatus == .ready } }
    public var sndReady: Bool { get { ready || activeConn?.connStatus == .sndReady } }
    public var active: Bool { get { contactStatus == .active } }
    public var nextSendGrpInv: Bool { get { contactGroupMemberId != nil && !contactGrpInvSent } }
    public var callReconnectSupported: Bool { (activeConn?.peerChatVRange.maxVersion ?? 0) >= CALL_RECONNECT_VERSION }
    public var canDeleteAndBan: Bool {
        sndReady && active && activeConn?.viaUserContactLink != nil && (activeConn?.peerChatVRange.maxVersion ?? 0) >= LINK_NOTICE_VERSION
    }
    public var nextConnectPrepared: Bool { active && preparedContact != nil && (activeConn == nil || activeConn?.connStatus == .prepared) }
    public var profileChangeProhibited: Bool { activeConn != nil }
    public var nextAcceptContactRequest: Bool {
        active &&
        (contactRequestId != nil || groupDirectInv != nil) &&
        (activeConn == nil || activeConn?.connStatus == .new || activeConn?.connStatus == .prepared)
    }
    public var sendMsgToConnect: Bool { nextSendGrpInv || nextConnectPrepared }
    public var displayName: String { localAlias == "" ? profile.displayName : localAlias }
    public var fullName: String { get { profile.fullName } }
    public var shortDescr: String? { profile.shortDescr }
    public var profileDescription: String? { profile.description }
    public var image: String? { get { profile.image } }
    public var contactLink: String? { get { profile.contactLink } }
    public var localAlias: String { profile.localAlias }
    public var verified: Bool { activeConn?.connectionCode != nil }

    public var directOrUsed: Bool {
        if let activeConn = activeConn {
            (activeConn.connLevel == 0 && !activeConn.viaGroupLink) || contactUsed
        } else {
            true
        }
    }

    public var isContactCard: Bool {
        (activeConn == nil || activeConn?.connStatus == .prepared) && profile.contactLink != nil && active && preparedContact == nil && contactRequestId == nil && groupDirectInv == nil
    }

    @inline(__always)
    public var isBot: Bool {
        profile.peerType == .bot
    }

    public var contactConnIncognito: Bool {
        activeConn?.customUserProfileId != nil
    }

    public var chatIcon: Image {
        peerTypeIcon(profile.peerType)
    }

    public func allowsFeature(_ feature: ChatFeature) -> Bool {
        switch feature {
        case .timedMessages: return mergedPreferences.timedMessages.contactPreference.allow != .no
        case .fullDelete: return mergedPreferences.fullDelete.contactPreference.allow != .no
        case .reactions: return mergedPreferences.reactions.contactPreference.allow != .no
        case .voice: return mergedPreferences.voice.contactPreference.allow != .no
        case .files: return mergedPreferences.files.contactPreference.allow != .no
        case .calls: return mergedPreferences.calls.contactPreference.allow != .no
        }
    }

    public func userAllowsFeature(_ feature: ChatFeature) -> Bool {
        switch feature {
        case .timedMessages: return mergedPreferences.timedMessages.userPreference.preference.allow != .no
        case .fullDelete: return mergedPreferences.fullDelete.userPreference.preference.allow != .no
        case .reactions: return mergedPreferences.reactions.userPreference.preference.allow != .no
        case .voice: return mergedPreferences.voice.userPreference.preference.allow != .no
        case .files: return mergedPreferences.files.userPreference.preference.allow != .no
        case .calls: return mergedPreferences.calls.userPreference.preference.allow != .no
        }
    }

    public static let sampleData = Contact(
        contactId: 1,
        localDisplayName: "alice",
        profile: LocalProfile.sampleData,
        activeConn: Connection.sampleData,
        contactUsed: true,
        contactStatus: .active,
        chatSettings: ChatSettings.defaults,
        userPreferences: Preferences.sampleData,
        mergedPreferences: ContactUserPreferences.sampleData,
        createdAt: previewDate,
        updatedAt: previewDate,
        contactGrpInvSent: false,
        chatTags: [],
        chatDeleted: false
    )
}

public struct PreparedContact: Decodable, Hashable {
    public var connLinkToConnect: CreatedConnLink
    public var uiConnLinkType: ConnectionMode
}

public struct GroupDirectInvitation: Decodable, Hashable {
    public var groupDirectInvLink: String
    public var fromGroupId_: Int64?
    public var fromGroupMemberId_: Int64?
    public var fromGroupMemberConnId_: Int64?
    public var groupDirectInvStartedConnection: Bool

    public var memberRemoved: Bool {
        fromGroupId_ == nil || fromGroupMemberId_ == nil || fromGroupMemberConnId_ == nil
    }

    public static let sampleData = GroupDirectInvitation(
        groupDirectInvLink: "simplex_link",
        fromGroupId_: 1,
        fromGroupMemberId_: 1,
        fromGroupMemberConnId_: 1,
        groupDirectInvStartedConnection: false
    )
}

public enum ConnectionMode: String, Decodable, Hashable {
    case inv
    case con
}

public enum ContactStatus: String, Decodable, Hashable {
    case active = "active"
    case deleted = "deleted"
    case deletedByUser = "deletedByUser"
    case rejected = "rejected"
}

public struct ContactRef: Decodable, Equatable, Hashable {
    var contactId: Int64
    public var agentConnId: String
    var connId: Int64
    var localDisplayName: ContactName

    public var id: ChatId { get { "@\(contactId)" } }
}

public struct Connection: Decodable, Hashable {
    public var connId: Int64
    public var agentConnId: String
    public var peerChatVRange: VersionRange
    public var connStatus: ConnStatus
    public var connLevel: Int
    public var viaUserContactLink: Int64?
    public var viaGroupLink: Bool
    public var customUserProfileId: Int64?
    public var connectionCode: SecurityCode?
    public var pqSupport: Bool
    public var pqEncryption: Bool
    public var pqSndEnabled: Bool?
    public var pqRcvEnabled: Bool?
    public var authErrCounter: Int
    public var quotaErrCounter: Int

    public var connectionStats: ConnectionStats? = nil

    private enum CodingKeys: String, CodingKey {
        case connId, agentConnId, peerChatVRange, connStatus, connLevel, viaUserContactLink, viaGroupLink, customUserProfileId, connectionCode, pqSupport, pqEncryption, pqSndEnabled, pqRcvEnabled, authErrCounter, quotaErrCounter
    }

    public var id: ChatId { get { ":\(connId)" } }

    public var connFailedErr: String? {
        if case let .failed(err) = connStatus { return err }
        return nil
    }

    public var connDisabled: Bool {
        authErrCounter >= 10 // authErrDisableCount in core
    }

    public var connInactive: Bool {
        quotaErrCounter >= 5 // quotaErrInactiveCount in core
    }

    public var connPQEnabled: Bool {
        pqSndEnabled == true && pqRcvEnabled == true
    }

    static let sampleData = Connection(
        connId: 1,
        agentConnId: "abc",
        peerChatVRange: VersionRange(1, 1),
        connStatus: .ready,
        connLevel: 0,
        viaGroupLink: false,
        pqSupport: false,
        pqEncryption: false,
        authErrCounter: 0,
        quotaErrCounter: 0
    )
}

public struct VersionRange: Decodable, Hashable {
    public init(_ minVersion: Int, _ maxVersion: Int) {
        self.minVersion = minVersion
        self.maxVersion = maxVersion
    }

    public var minVersion: Int
    public var maxVersion: Int
}

public struct SecurityCode: Decodable, Equatable, Hashable {
    public init(securityCode: String, verifiedAt: Date) {
        self.securityCode = securityCode
        self.verifiedAt = verifiedAt
    }

    public var securityCode: String
    public var verifiedAt: Date
}

public struct UserContact: Decodable, Hashable {
    public var userContactLinkId: Int64
//    public var connReqContact: String
    public var groupId: Int64?

    public init(userContactLinkId: Int64) {
        self.userContactLinkId = userContactLinkId
    }

    public var id: String {
        "@>\(userContactLinkId)"
    }
}

public struct UserContactRequest: Decodable, NamedChat, Hashable {
    var contactRequestId: Int64
    public var userContactLinkId_: Int64?
    public var cReqChatVRange: VersionRange
    var localDisplayName: ContactName
    public var profile: LocalProfile
    var createdAt: Date
    public var updatedAt: Date

    public var id: ChatId { get { contactRequestChatId(contactRequestId) } }
    public var apiId: Int64 { get { contactRequestId } }
    var ready: Bool { get { true } }
    public var displayName: String { get { profile.displayName } }
    public var shortDescr: String? { profile.shortDescr }
    public var profileDescription: String? { profile.description }
    public var fullName: String { get { profile.fullName } }
    public var image: String? { get { profile.image } }
    public var localAlias: String { "" }

    public static let sampleData = UserContactRequest(
        contactRequestId: 1,
        userContactLinkId_: 1,
        cReqChatVRange: VersionRange(1, 1),
        localDisplayName: "alice",
        profile: LocalProfile.sampleData,
        createdAt: .now,
        updatedAt: .now
    )
}

public func contactRequestChatId(_ contactRequestId: Int64) -> ChatId {
    return "<@\(contactRequestId)"
}

public struct PendingContactConnection: Decodable, NamedChat, Hashable {
    public var pccConnId: Int64
    var pccAgentConnId: String
    var pccConnStatus: ConnStatus
    public var viaContactUri: Bool
    public var groupLinkId: String?
    public var customUserProfileId: Int64?
    public var connLinkInv: CreatedConnLink?
    public var localAlias: String
    var createdAt: Date
    public var updatedAt: Date

    public var id: ChatId { get { ":\(pccConnId)" } }
    public var apiId: Int64 { get { pccConnId } }
    var ready: Bool { get { false } }
    var localDisplayName: String {
        get { String.localizedStringWithFormat(NSLocalizedString("connection:%@", comment: "connection information"), pccConnId) }
    }
    public var displayName: String {
        get {
            if let initiated = pccConnStatus.initiated {
                return viaContactUri
                ? NSLocalizedString("requested to connect", comment: "chat list item title")
                : initiated
                ? NSLocalizedString("invited to connect", comment: "chat list item title")
                : NSLocalizedString("accepted invitation", comment: "chat list item title")
            } else {
                // this should not be in the list
                return NSLocalizedString("connection established", comment: "chat list item title (it should not be shown")
            }
        }
    }
    public var fullName: String { get { "" } }
    public var shortDescr: String? { nil }
    public var image: String? { get { nil } }
    public var initiated: Bool { get { (pccConnStatus.initiated ?? false) && !viaContactUri } }

    public var incognito: Bool {
        customUserProfileId != nil
    }

    public var description: String {
        get {
            if let initiated = pccConnStatus.initiated {
                var desc: String
                if initiated && !viaContactUri {
                    if incognito {
                        desc = NSLocalizedString("you shared one-time link incognito", comment: "chat list item description")
                    } else {
                        desc = NSLocalizedString("you shared one-time link", comment: "chat list item description")
                    }
                } else if viaContactUri {
                    if groupLinkId != nil {
                        if incognito {
                            desc = NSLocalizedString("incognito via group link", comment: "chat list item description")
                        } else {
                            desc = NSLocalizedString("via group link", comment: "chat list item description")
                        }
                    } else {
                        if incognito {
                            desc = NSLocalizedString("incognito via contact address link", comment: "chat list item description")
                        } else {
                            desc = NSLocalizedString("via contact address link", comment: "chat list item description")
                        }
                    }
                } else {
                    if incognito {
                        desc = NSLocalizedString("incognito via one-time link", comment: "chat list item description")
                    } else {
                        desc = NSLocalizedString("via one-time link", comment: "chat list item description")
                    }
                }
                return desc
            } else {
                return ""
            }
        }
    }

    public static func getSampleData(_ status: ConnStatus = .new, viaContactUri: Bool = false) -> PendingContactConnection {
        PendingContactConnection(
            pccConnId: 1,
            pccAgentConnId: "abcd",
            pccConnStatus: status,
            viaContactUri: viaContactUri,
            localAlias: "",
            createdAt: .now,
            updatedAt: .now
        )
    }
}

public enum ConnStatus: Decodable, Hashable {
    case new
    case prepared
    case joined
    case requested
    case accepted
    case sndReady
    case ready
    case deleted
    case failed(connError: String)

    var initiated: Bool? {
        get {
            switch self {
            case .new: return true
            case .prepared: return false
            case .joined: return false
            case .requested: return true
            case .accepted: return true
            case .sndReady: return nil
            case .ready: return nil
            case .deleted: return nil
            case .failed: return nil
            }
        }
    }
}

public struct Group: Decodable, Hashable {
    public var groupInfo: GroupInfo
    public var members: [GroupMember]

    public init(groupInfo: GroupInfo, members: [GroupMember]) {
        self.groupInfo = groupInfo
        self.members = members
    }
}

public struct GroupInfo: Identifiable, Decodable, NamedChat, Hashable {
    public var groupId: Int64
    public var useRelays: Bool
    public var relayOwnStatus: RelayStatus? = nil
    public var localDisplayName: GroupName
    public var groupProfile: GroupProfile
    public var businessChat: BusinessChatInfo?
    public var fullGroupPreferences: FullGroupPreferences
    public var membership: GroupMember
    public var chatSettings: ChatSettings
    var createdAt: Date
    var updatedAt: Date
    var chatTs: Date?
    public var preparedGroup: PreparedGroup?
    public var uiThemes: ThemeModeOverrides?
    public var groupSummary: GroupSummary
    public var membersRequireAttention: Int

    public var id: ChatId { get { "#\(groupId)" } }
    public var apiId: Int64 { get { groupId } }
    public var ready: Bool { get { true } }
    public var nextConnectPrepared: Bool { if let preparedGroup { !preparedGroup.connLinkStartedConnection } else { false } }
    public var profileChangeProhibited: Bool { preparedGroup?.connLinkPreparedConnection ?? false }
    public var isChannel: Bool { groupProfile.isChannel }
    public var displayName: String { localAlias == "" ? groupProfile.displayName : localAlias }
    public var fullName: String { get { groupProfile.fullName } }
    public var shortDescr: String? { groupProfile.shortDescr }
    public var profileDescription: String? { businessChat != nil ? groupProfile.description : nil }
    public var image: String? { get { groupProfile.image } }
    public var chatTags: [Int64]
    public var chatItemTTL: Int64?
    public var localAlias: String
    public var groupDomainVerified: DomainVerification?

    public var isOwner: Bool {
        return membership.memberRole == .owner && membership.memberCurrent
    }

    public var isCustomerChatOwner: Bool {
        isOwner && membership.memberActive && businessChat?.chatType == .customer
    }

    public func canDeleteAndBanCustomer(_ members: [GroupMember]) -> Bool {
        isCustomerChatOwner && members.contains { $0.memberId == businessChat?.customerId && $0.canBanAndRemove(groupInfo: self) }
    }

    public var canDelete: Bool {
        return membership.memberRole == .owner || !membership.memberCurrentOrPending
    }

    public var canAddMembers: Bool {
        return membership.memberRole >= .admin && membership.memberActive
    }

    public var canModerate: Bool {
        return membership.memberRole >= .moderator && membership.memberActive
    }

    public var chatIconName: String {
        if useRelays {
            "antenna.radiowaves.left.and.right.circle.fill"
        } else {
            switch businessChat?.chatType {
            case .none: "person.2.circle.fill"
            case .business: "briefcase.circle.fill"
            case .customer: "person.crop.circle.fill"
            }
        }
    }

    public static let sampleData = GroupInfo(
        groupId: 1,
        useRelays: false,
        localDisplayName: "team",
        groupProfile: GroupProfile.sampleData,
        fullGroupPreferences: FullGroupPreferences.sampleData,
        membership: GroupMember.sampleData,
        chatSettings: ChatSettings.defaults,
        createdAt: .now,
        updatedAt: .now,
        groupSummary: GroupSummary(currentMembers: 0),
        membersRequireAttention: 0,
        chatTags: [],
        localAlias: ""
    )
}

public struct PreparedGroup: Decodable, Hashable {
    public var connLinkToConnect: CreatedConnLink
    public var connLinkPreparedConnection: Bool
    public var connLinkStartedConnection: Bool
}

public struct GroupRef: Decodable, Hashable {
    public var groupId: Int64
    var localDisplayName: GroupName
}

public enum GroupType: Codable, Hashable {
    case channel
    case unknown(type: String)

    public init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        let type = try container.decode(String.self)
        switch type {
        case "channel": self = .channel
        default: self = .unknown(type: type)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        switch self {
        case .channel: try container.encode("channel")
        case let .unknown(type): try container.encode(type)
        }
    }
}

public struct PublicGroupAccess: Codable, Hashable {
    public init(groupWebPage: String? = nil, groupDomainClaim: SimplexDomainClaim? = nil, domainWebPage: Bool = false, allowEmbedding: Bool = false) {
        self.groupWebPage = groupWebPage
        self.groupDomainClaim = groupDomainClaim
        self.domainWebPage = domainWebPage
        self.allowEmbedding = allowEmbedding
    }

    public var groupWebPage: String?
    public var groupDomainClaim: SimplexDomainClaim?
    public var domainWebPage: Bool = false
    public var allowEmbedding: Bool = false
}

public struct SimplexDomainClaim: Codable, Hashable {
    public init(domain: String, proof: SimplexDomainProof? = nil) {
        self.domain = domain
        self.proof = proof
    }
    public var domain: String
    public var proof: SimplexDomainProof?

    public var shortName: String {
        domain.hasSuffix(".simplex") ? String(domain.dropLast(".simplex".count)) : domain
    }
}

public enum DomainVerification: String, Codable, Hashable {
    case failed
    case verified
    case moved
}

public enum SimplexDomainError: Decodable, Hashable {
    case noValidLink
    case unknownDomain
    case nameWarning(nameWarning: NameWarning)
}

public enum NameWarning: Decodable, Hashable {
    case expired(expiredAt: Date, graceUntil: Date?)
    case available(price: NamePrice)
    case reservedForCommunity
    case notRegistered
}

public struct NamePrice: Decodable, Hashable {
    public var amount: Int64
    public var years: Int
}

public struct RelayCapabilities: Codable, Hashable {
    public var webDomain: String?
}

public struct PublicGroupProfile: Codable, Hashable {
    public var groupType: GroupType
    public var groupLink: String
    public var publicGroupId: String
    public var publicGroupAccess: PublicGroupAccess?
}

public struct GroupProfile: Codable, NamedChat, Hashable {
    public init(
        displayName: String,
        fullName: String,
        shortDescr: String? = nil,
        description: String? = nil,
        image: String? = nil,
        publicGroup: PublicGroupProfile? = nil,
        groupPreferences: GroupPreferences? = nil,
        memberAdmission: GroupMemberAdmission? = nil
    ) {
        self.displayName = displayName
        self.fullName = fullName
        self.shortDescr = shortDescr
        self.description = description
        self.image = image
        self.publicGroup = publicGroup
        self.groupPreferences = groupPreferences
        self.memberAdmission = memberAdmission
    }

    public var displayName: String
    public var fullName: String
    public var shortDescr: String?
    public var description: String?
    public var image: String?
    public var publicGroup: PublicGroupProfile?
    public var groupPreferences: GroupPreferences?
    public var memberAdmission: GroupMemberAdmission?
    public var chatLayout: ChatLayout?
    public var localAlias: String { "" }

    public var memberAdmission_: GroupMemberAdmission {
        get { self.memberAdmission ?? GroupMemberAdmission() }
        set { memberAdmission = newValue }
    }

    public var isChannel: Bool { publicGroup?.groupType == .channel }

    public static let sampleData = GroupProfile(
        displayName: "team",
        fullName: "My Team"
    )
}

public struct GroupMemberAdmission: Codable, Hashable {
    public var review: MemberCriteria?

    public init(
        review: MemberCriteria? = nil
    ) {
        self.review = review
    }

    public static let sampleData = GroupMemberAdmission(
        review: .all
    )
}

public enum MemberCriteria: String, Codable, Identifiable, Hashable {
    case all

    public static var values: [MemberCriteria] { [.all] }

    public var id: Self { self }

    public var text: String {
        switch self {
        case .all: return NSLocalizedString("all", comment: "member criteria value")
        }
    }
}

public struct ContactShortLinkData: Codable, Hashable {
    public var profile: Profile
    public var message: MsgContent?
    public var business: Bool
    public var chatLayout: ChatLayout?
    // set by the core when building the connection plan: the link profile's badge, verified and crypto-free
    public var localBadge: LocalBadge?
}

public struct GroupSummary: Decodable, Hashable {
    public var currentMembers: Int64
    public var publicMemberCount: Int64?

    public init(currentMembers: Int64 = 0, publicMemberCount: Int64? = nil) {
        self.currentMembers = currentMembers
        self.publicMemberCount = publicMemberCount
    }
}

public struct PublicGroupData: Codable, Hashable {
    public var publicMemberCount: Int64
}

public struct GroupShortLinkData: Codable, Hashable {
    public var groupProfile: GroupProfile
    public var publicGroupData: PublicGroupData?
}

public enum MsgSigStatus: String, Decodable, Equatable, Hashable {
    case verified
    case signedNoKey
}

public enum MsgVerified: Decodable, Equatable, Hashable {
    case signed(sigStatus: MsgSigStatus)
    case sigMissing

    public var verified: Bool {
        if case let .signed(sigStatus) = self { return sigStatus == .verified }
        return false
    }

    public var sigMissingInfo: (String, String)? {
        switch self {
        case .sigMissing: return (
                NSLocalizedString("Signature missing", comment: "alert title"),
                NSLocalizedString("Sent before the channel started signing, or fake.", comment: "alert message")
            )
        default: return nil
        }
    }
}

public enum RelayStatus: String, Decodable, Equatable, Hashable {
    case new
    case invited
    case accepted
    case acknowledgedRoster
    case active
    case inactive
    case rejected
}

public struct RelayProfile: Codable, Equatable, Hashable {
    public var displayName: String
    public var fullName: String
    public var shortDescr: String?
    public var image: String?
}

public struct UserChatRelay: Identifiable, Codable, Equatable, Hashable {
    public var chatRelayId: Int64?
    public var address: String
    public var relayProfile: RelayProfile
    public var domains: [String]
    public var preset: Bool
    public var tested: Bool?
    public var enabled: Bool
    public var deleted: Bool
    public var createdAt = Date()

    public var displayName: String {
        get { relayProfile.displayName }
        set { relayProfile.displayName = newValue }
    }

    public init(chatRelayId: Int64? = nil, address: String, name: String, domains: [String], preset: Bool, tested: Bool? = nil, enabled: Bool, deleted: Bool, createdAt: Date = Date()) {
        self.chatRelayId = chatRelayId
        self.address = address
        self.relayProfile = RelayProfile(displayName: name, fullName: "", shortDescr: nil, image: nil)
        self.domains = domains
        self.preset = preset
        self.tested = tested
        self.enabled = enabled
        self.deleted = deleted
        self.createdAt = createdAt
    }

    public static func == (l: UserChatRelay, r: UserChatRelay) -> Bool {
        l.chatRelayId == r.chatRelayId && l.address == r.address && l.relayProfile == r.relayProfile && l.domains == r.domains &&
        l.preset == r.preset && l.tested == r.tested && l.enabled == r.enabled && l.deleted == r.deleted
    }

    public var id: String { "\(address) \(createdAt)" }

    public enum CodingKeys: CodingKey {
        case chatRelayId
        case address
        case relayProfile
        case domains
        case preset
        case tested
        case enabled
        case deleted
    }
}

public struct GroupRelay: Identifiable, Decodable, Equatable, Hashable {
    public var groupRelayId: Int64
    public var groupMemberId: Int64
    public var userChatRelay: UserChatRelay
    public var relayStatus: RelayStatus
    public var relayLink: String?
    public var relayCap: RelayCapabilities
    public var id: Int64 { groupRelayId }
}

extension RelayStatus {
    public var text: LocalizedStringKey {
        switch self {
        case .new: "new"
        case .invited: "invited"
        case .accepted: "accepted"
        case .acknowledgedRoster: "acknowledged roster"
        case .active: "active"
        case .inactive: "inactive"
        case .rejected: "rejected"
        }
    }
}

public struct BusinessChatInfo: Decodable, Hashable {
    public var chatType: BusinessChatType
    public var businessId: String
    public var customerId: String
    public var businessDomain: SimplexDomainClaim?

    public static let sampleData = BusinessChatInfo(
        chatType: .customer,
        businessId: "business",
        customerId: "customer"
    )
}

public enum BusinessChatType: String, Codable, Hashable {
    case business
    case customer
}

public struct GroupMember: Identifiable, Decodable, Hashable {
    public var groupMemberId: Int64
    public var groupId: Int64
    public var memberId: String
    public var memberRole: GroupMemberRole
    public var memberCategory: GroupMemberCategory
    public var memberStatus: GroupMemberStatus
    public var memberSettings: GroupMemberSettings
    public var blockedByAdmin: Bool
    public var invitedBy: InvitedBy
    public var localDisplayName: ContactName
    public var memberProfile: LocalProfile
    public var memberContactId: Int64?
    public var memberContactProfileId: Int64
    public var activeConn: Connection?
    public var supportChat: GroupSupportChat?
    public var memberChatVRange: VersionRange
    public var relayLink: String?
    public var memberVerifiedCode: SecurityCode?

    public var id: String { groupMemberEntityId(groupId, groupMemberId) }
    public var ready: Bool { get { activeConn?.connStatus == .ready } }
    public var sndReady: Bool { get { ready || activeConn?.connStatus == .sndReady } }
    public var sendMsgEnabled: Bool { get {
        sndReady
        && memberCurrent
        && !(activeConn?.connectionStats?.ratchetSyncSendProhibited ?? false)
        && !(activeConn?.connDisabled ?? true)
    } }
    public var displayName: String {
        get {
            let p = memberProfile
            let name = p.localAlias == "" ? p.displayName : p.localAlias
            return unknownMember(name)
        }
    }
    public var fullName: String { get { memberProfile.fullName } }
    public var image: String? { get { memberProfile.image } }
    public var contactLink: String? { get { memberProfile.contactLink } }
    public var nameBadge: LocalBadge? { memberProfile.localBadge }
    public var verified: Bool { memberVerifiedCode != nil || activeConn?.connectionCode != nil }
    public var blocked: Bool { blockedByAdmin || !memberSettings.showMessages }

    var directChatId: ChatId? {
        get {
            if let chatId = memberContactId {
                return "@\(chatId)"
            } else {
                return nil
            }
        }
    }

    public var chatViewName: String {
        get {
            let p = memberProfile
            let name = (
                p.localAlias == ""
                ? p.displayName + (p.fullName == "" || p.fullName == p.displayName ? "" : " / \(p.fullName)")
                : p.localAlias
            )
            return unknownMember(name)
        }
    }

    private func unknownMember(_ name: String) -> String {
        memberStatus == .memUnknown
        ? (
            memberId.hasPrefix(name)
            // unknown member was created using memberId for name
            ? String.localizedStringWithFormat(NSLocalizedString("Member %@", comment: "past/unknown group member"), name)
            // unknown member was created with name
            : name
        )
        : name
    }

    public var localAliasAndFullName: String {
        get {
            let p = memberProfile
            let fullName = p.displayName + (p.fullName == "" || p.fullName == p.displayName ? "" : " / \(p.fullName)")
            let name = p.localAlias == "" ? fullName : "\(p.localAlias) (\(fullName))"

            return unknownMember(name)
        }
    }

    public var memberActive: Bool {
        switch memberStatus {
        case .memRejected: return false
        case .memRemoved: return false
        case .memLeft: return false
        case .memGroupDeleted: return false
        case .memUnknown: return false
        case .memInvited: return false
        case .memPendingApproval: return true
        case .memPendingReview: return true
        case .memIntroduced: return false
        case .memIntroInvited: return false
        case .memAccepted: return false
        case .memAnnounced: return false
        case .memConnected: return true
        case .memComplete: return true
        case .memCreator: return true
        }
    }

    public var memberCurrent: Bool {
        switch memberStatus {
        case .memRejected: return false
        case .memRemoved: return false
        case .memLeft: return false
        case .memGroupDeleted: return false
        case .memUnknown: return false
        case .memInvited: return false
        case .memPendingApproval: return false
        case .memPendingReview: return false
        case .memIntroduced: return true
        case .memIntroInvited: return true
        case .memAccepted: return true
        case .memAnnounced: return true
        case .memConnected: return true
        case .memComplete: return true
        case .memCreator: return true
        }
    }

    public var memberPending: Bool {
        switch memberStatus {
        case .memPendingApproval: return true
        case .memPendingReview: return true
        default: return false
        }
    }

    public var memberCurrentOrPending: Bool {
        memberCurrent || memberPending
    }

    public func canBeRemoved(groupInfo: GroupInfo) -> Bool {
        let userRole = groupInfo.membership.memberRole
        return userRole >= .admin && userRole >= memberRole && groupInfo.membership.memberActive
    }

    public func canChangeRoleTo(groupInfo: GroupInfo) -> [GroupMemberRole]? {
        if memberRole == .relay || !canBeRemoved(groupInfo: groupInfo) || memberStatus == .memRemoved || memberStatus == .memLeft || memberPending { return nil }
        if groupInfo.useRelays && !groupInfo.isOwner { return nil }
        let userRole = groupInfo.membership.memberRole
        if groupInfo.useRelays {
            return [.observer, .member, .moderator]
        } else {
            return GroupMemberRole.supportedRoles.filter { $0 <= userRole }
        }
    }

    public func canBlockForAll(groupInfo: GroupInfo) -> Bool {
        let userRole = groupInfo.membership.memberRole
        return memberRole != .relay && memberRole < .moderator
            && userRole >= .moderator && userRole >= memberRole && groupInfo.membership.memberActive
            && ![.memRejected, .memRemoved, .memLeft, .memGroupDeleted].contains(memberStatus)
    }

    public func canBanAndRemove(groupInfo: GroupInfo) -> Bool {
        canBeRemoved(groupInfo: groupInfo) && memberCurrentOrPending && memberRole < .moderator && versionRange.maxVersion >= LINK_NOTICE_VERSION
    }

    public var canReceiveReports: Bool {
        memberRole >= .moderator && versionRange.maxVersion >= REPORTS_VERSION
    }

    public var supportChatNotRead: Bool {
        if let supportChat = supportChat,
           supportChat.memberAttention > 0 || supportChat.mentions > 0 || supportChat.unread > 0 {
            true
        } else {
            false
        }
    }

    public var versionRange: VersionRange {
        if let activeConn {
            activeConn.peerChatVRange
        } else {
            memberChatVRange
        }
    }

    public var memberIncognito: Bool {
        memberProfile.profileId != memberContactProfileId
    }

    public static let sampleData = GroupMember(
        groupMemberId: 1,
        groupId: 1,
        memberId: "abcd",
        memberRole: .admin,
        memberCategory: .inviteeMember,
        memberStatus: .memComplete,
        memberSettings: GroupMemberSettings(showMessages: true),
        blockedByAdmin: false,
        invitedBy: .user,
        localDisplayName: "alice",
        memberProfile: LocalProfile.sampleData,
        memberContactId: 1,
        memberContactProfileId: 1,
        activeConn: Connection.sampleData,
        memberChatVRange: VersionRange(2, 12)
    )
}

public func groupMemberEntityId(_ groupId: Int64, _ groupMemberId: Int64) -> String {
    "#\(groupId) @\(groupMemberId)"
}

public struct GroupSupportChat: Codable, Hashable {
    public var chatTs: Date
    public var unread: Int
    public var memberAttention: Int
    public var mentions: Int
}

public struct GroupMemberSettings: Codable, Hashable {
    public var showMessages: Bool
}

public struct GroupMemberRef: Decodable, Hashable {
    var groupMemberId: Int64
    var profile: Profile
}

public struct GroupMemberIds: Decodable, Hashable {
    var groupMemberId: Int64
    var groupId: Int64
}

public enum GroupMemberRole: String, Identifiable, CaseIterable, Comparable, Codable, Hashable {
    case relay
    case observer
    case author
    case member
    case moderator
    case admin
    case owner

    public var id: Self { self }

    public static var supportedRoles: [GroupMemberRole] = [.observer, .member, .moderator, .admin, .owner]

    public func text(isChannel: Bool) -> String {
        switch self {
        case .relay: return NSLocalizedString("relay", comment: "member role")
        case .observer: return isChannel
            ? NSLocalizedString("subscriber", comment: "member role")
            : NSLocalizedString("observer", comment: "member role")
        case .author: return NSLocalizedString("author", comment: "member role")
        case .member: return isChannel
            ? NSLocalizedString("contributor", comment: "member role")
            : NSLocalizedString("member", comment: "member role")
        case .moderator: return NSLocalizedString("moderator", comment: "member role")
        case .admin: return NSLocalizedString("admin", comment: "member role")
        case .owner: return NSLocalizedString("owner", comment: "member role")
        }
    }

    private var comparisonValue: Int {
        switch self {
        case .relay: 0
        case .observer: 1
        case .author: 2
        case .member: 3
        case .moderator: 4
        case .admin: 5
        case .owner: 6
        }
    }

    public static func < (lhs: Self, rhs: Self) -> Bool {
        return lhs.comparisonValue < rhs.comparisonValue
    }
}

public enum GroupMemberCategory: String, Decodable, Hashable {
    case userMember = "user"
    case inviteeMember = "invitee"
    case hostMember = "host"
    case preMember = "pre"
    case postMember = "post"
}

public enum GroupMemberStatus: String, Decodable, Hashable {
    case memRejected = "rejected"
    case memRemoved = "removed"
    case memLeft = "left"
    case memGroupDeleted = "deleted"
    case memUnknown = "unknown"
    case memInvited = "invited"
    case memPendingApproval = "pending_approval"
    case memPendingReview = "pending_review"
    case memIntroduced = "introduced"
    case memIntroInvited = "intro-inv"
    case memAccepted = "accepted"
    case memAnnounced = "announced"
    case memConnected = "connected"
    case memComplete = "complete"
    case memCreator = "creator"

    public var text: LocalizedStringKey {
        switch self {
        case .memRejected: return "rejected"
        case .memRemoved: return "removed"
        case .memLeft: return "left"
        case .memGroupDeleted: return "group deleted"
        case .memUnknown: return "unknown status"
        case .memInvited: return "invited"
        case .memPendingApproval: return "pending approval"
        case .memPendingReview: return "pending review"
        case .memIntroduced: return "connecting (introduced)"
        case .memIntroInvited: return "connecting (introduction invitation)"
        case .memAccepted: return "connecting (accepted)"
        case .memAnnounced: return "connecting (announced)"
        case .memConnected: return "member connected"
        case .memComplete: return "complete"
        case .memCreator: return "creator"
        }
    }

    public var shortText: LocalizedStringKey {
        switch self {
        case .memRejected: return "rejected"
        case .memRemoved: return "removed"
        case .memLeft: return "left"
        case .memGroupDeleted: return "group deleted"
        case .memUnknown: return "unknown"
        case .memInvited: return "invited"
        case .memPendingApproval: return "pending"
        case .memPendingReview: return "review"
        case .memIntroduced: return "connecting"
        case .memIntroInvited: return "connecting"
        case .memAccepted: return "connecting"
        case .memAnnounced: return "connecting"
        case .memConnected: return "member connected"
        case .memComplete: return "complete"
        case .memCreator: return "creator"
        }
    }
}

public struct NoteFolder: Identifiable, Decodable, NamedChat, Hashable {
    public var noteFolderId: Int64
    public var favorite: Bool
    public var unread: Bool
    var createdAt: Date
    public var updatedAt: Date
    var chatTs: Date

    public var id: ChatId { get { "*\(noteFolderId)" } }
    public var apiId: Int64 { get { noteFolderId } }
    public var ready: Bool { get { true } }
    public var displayName: String { get { ChatInfo.privateNotesChatName } }
    public var fullName: String { get { "" } }
    public var shortDescr: String? { nil }
    public var image: String? { get { nil } }
    public var localAlias: String { get { "" } }

    public var canEdit: Bool { true }

    public var canDelete: Bool { true }

    public var canAddMembers: Bool { false }

    public static let sampleData = NoteFolder(
        noteFolderId: 1,
        favorite: false,
        unread: false,
        createdAt: .now,
        updatedAt: .now,
        chatTs: .now
    )
}

public enum InvitedBy: Decodable, Hashable {
    case contact(byContactId: Int64)
    case user
    case unknown
}

public enum ConnectionEntity: Decodable, Hashable {
    case rcvDirectMsgConnection(entityConnection: Connection, contact: Contact?)
    case rcvGroupMsgConnection(entityConnection: Connection, groupInfo: GroupInfo, groupMember: GroupMember)
    case userContactConnection(entityConnection: Connection, userContact: UserContact)

    public var id: String? {
        switch self {
        case let .rcvDirectMsgConnection(conn, contact):
            contact?.id ?? conn.id
        case let .rcvGroupMsgConnection(_, _, groupMember):
            groupMember.id
        case let .userContactConnection(_, userContact):
            userContact.id
        }
    }

    // public var localDisplayName: String? {
    //     switch self {
    //     case let .rcvDirectMsgConnection(conn, contact):
    //         if let name = contact?.localDisplayName { "@\(name)" } else { conn.id }
    //     case let .rcvGroupMsgConnection(_, g, m):
    //         "#\(g.localDisplayName) @\(m.localDisplayName)"
    //     case let .userContactConnection(_, userContact):
    //         userContact.id
    //     default:
    //         nil
    //     }
    // }

    public var conn: Connection {
        switch self {
        case let .rcvDirectMsgConnection(entityConnection, _): entityConnection
        case let .rcvGroupMsgConnection(entityConnection, _, _): entityConnection
        case let .userContactConnection(entityConnection, _): entityConnection
        }
    }
}

public struct NtfConn: Decodable, Hashable {
    public var user: User
    public var agentConnId: String
    public var agentDbQueueId: Int64
    public var connEntity: ConnectionEntity
    public var expectedMsg_: NtfMsgInfo?
}

public struct NtfMsgInfo: Decodable, Hashable {
    public var msgId: String
    public var msgTs: Date
}

public enum RcvNtfMsgInfo: Decodable {
    case info(ntfMsgInfo: NtfMsgInfo?)
    case error(ntfMsgError: AgentErrorType)

    @inline(__always)
    public var noMsg: Bool {
        if case let .info(msg) = self { msg == nil } else { true }
    }

    @inline(__always)
    public var isError: Bool {
        if case .error = self { true } else { false }
    }
}

let iso8601DateFormatter = {
    let f = ISO8601DateFormatter()
    f.formatOptions = [.withInternetDateTime]
    return f
}()

// used in apiGetConnNtfMessages
public struct ConnMsgReq {
    public var msgConnId: String
    public var msgDbQueueId: Int64
    public var msgTs: Date // SystemTime encodes as a number, should be taken from NtfMsgInfo

    public init(msgConnId: String, msgDbQueueId: Int64, msgTs: Date) {
        self.msgConnId = msgConnId
        self.msgDbQueueId = msgDbQueueId
        self.msgTs = msgTs
    }

    public var cmdString: String {
        "\(msgConnId):\(msgDbQueueId):\(iso8601DateFormatter.string(from: msgTs))"
    }
}

public struct NtfMsgAckInfo: Decodable, Hashable {
    public var msgId: String
    public var msgTs_: Date?
}

public struct ChatItemDeletion: Decodable, Hashable {
    public var deletedChatItem: AChatItem
    public var toChatItem: AChatItem? = nil
}

public struct AChatItem: Decodable, Hashable {
    public var chatInfo: ChatInfo
    public var chatItem: ChatItem
}

public struct AChatItemUpdate: Decodable, Hashable {
    public var chatInfo: ChatInfo
    public var chatItem: ChatItem
    public var prevChatItem: ChatItem

    public var showNotification: Bool {
        (chatItem.isRaised(from: prevChatItem) || chatItem.isAsNew(from: prevChatItem)) && chatInfo.ntfsEnabled(chatItem: chatItem) && chatItem.showNotification
    }

    public var userUnreadChange: Int {
        unreadCountChange(prevChatItem, chatItem) { chatInfo.ntfsEnabled(chatItem: $0) && chatInfo.countedForUser($0) }
    }
}

public struct CIMentionMember: Decodable, Hashable {
    public var groupMemberId: Int64
    public var displayName: String
    public var localAlias: String?
    public var memberRole: GroupMemberRole
}

public struct CIMention: Decodable, Hashable {
    public var memberId: String
    public var memberRef: CIMentionMember?

    public init(groupMember m: GroupMember) {
        self.memberId = m.memberId
        self.memberRef = CIMentionMember(
            groupMemberId: m.groupMemberId,
            displayName: m.memberProfile.displayName,
            localAlias: m.memberProfile.localAlias,
            memberRole: m.memberRole
        )
    }
}

public struct ACIReaction: Decodable, Hashable {
    public var chatInfo: ChatInfo
    public var chatReaction: CIReaction
}

public struct MemberReaction: Decodable, Hashable {
    public var groupMember: GroupMember
    public var reactionTs: Date
}

public struct CIReaction: Decodable, Hashable {
    public var chatDir: CIDirection
    public var chatItem: ChatItem
    public var sentAt: Date
    public var reaction: MsgReaction
}

public struct ChatItem: Identifiable, Decodable, Hashable {
    public init(chatDir: CIDirection, meta: CIMeta, content: CIContent, formattedText: [FormattedText]? = nil, markdownBlocks: [MarkdownBlock]? = nil, mentions: [String: CIMention]? = nil, quotedItem: CIQuote? = nil, reactions: [CIReactionCount] = [], file: CIFile? = nil) {
        self.chatDir = chatDir
        self.meta = meta
        self.content = content
        self.formattedText = formattedText
        self.markdownBlocks = markdownBlocks
        self.mentions = mentions
        self.quotedItem = quotedItem
        self.reactions = reactions
        self.file = file
    }

    public var chatDir: CIDirection
    public var meta: CIMeta
    public var content: CIContent
    public var formattedText: [FormattedText]?
    public var markdownBlocks: [MarkdownBlock]?
    public var mentions: [String: CIMention]?
    public var quotedItem: CIQuote?
    public var reactions: [CIReactionCount]
    public var file: CIFile?

    public var viewTimestamp = Date.now
    public var isLiveDummy: Bool = false

    private enum CodingKeys: String, CodingKey {
        case chatDir, meta, content, formattedText, markdownBlocks, mentions, quotedItem, reactions, file
    }

    public var id: Int64 { meta.itemId }

    public var viewId: String { "\(meta.itemId) \(viewTimestamp.timeIntervalSince1970)" }

    public var timestampText: Text { meta.timestampText }

    public var text: String { text(isChannel: false) }

    public func text(isChannel: Bool) -> String {
        switch (content.text(isChannel: isChannel), content.msgContent, file) {
        case let ("", .some(.voice(_, duration)), _): return "Voice message (\(durationText(duration)))"
        case let ("", _, .some(file)): return file.fileName
        default: return content.text(isChannel: isChannel)
        }
    }

    public var isRcvNew: Bool { meta.isRcvNew }

    public func isRaised(from prevItem: ChatItem) -> Bool {
        meta.highPriority && !prevItem.meta.highPriority
    }

    public func isAsNew(from prevItem: ChatItem) -> Bool {
        meta.itemTs != prevItem.meta.itemTs
    }

    public var isDeletedContent: Bool {
        switch content {
        case .sndDeleted: return true
        case .rcvDeleted: return true
        case .sndModerated: return true
        case .rcvModerated: return true
        case .rcvBlocked: return true
        default: return false
        }
    }

    public var memberConnected: GroupMember? {
        switch chatDir {
        case let .groupRcv(groupMember):
            switch content {
            case .rcvGroupEvent(rcvGroupEvent: .memberConnected): return groupMember
            default: return nil
            }
        default: return nil
        }
    }

    public var mergeCategory: CIMergeCategory? {
        if meta.itemDeleted != nil {
            chatDir.sent ? .sndItemDeleted : .rcvItemDeleted
        } else {
            switch content {
            case .rcvChatFeature: .chatFeature
            case .sndChatFeature: .chatFeature
            case .rcvGroupFeature: .chatFeature
            case .sndGroupFeature: .chatFeature
            case let.rcvGroupEvent(event):
                switch event {
                case .userRole: nil
                case .userDeleted: nil
                case .groupDeleted: nil
                case .memberCreatedContact: nil
                case .newMemberPendingReview: nil
                default: .rcvGroupEvent
                }
            case let .sndGroupEvent(event):
                switch event {
                case .userRole: nil
                case .userLeft: nil
                case .memberAccepted: nil
                case .userPendingReview: nil
                default: .sndGroupEvent
                }
            default:
                nil
            }
        }
    }

    public var showNotification: Bool {
        switch content {
        case .sndMsgContent: return false
        case .rcvMsgContent: return meta.itemDeleted == nil && !meta.silent
        case .sndDeleted: return false
        case .rcvDeleted: return false
        case .sndCall: return false
        case .rcvCall: return false // notification is shown on .callInvitation instead
        case .rcvIntegrityError: return false
        case .rcvDecryptionError: return false
        case .rcvMsgError: return false
        case .rcvGroupInvitation: return true
        case .sndGroupInvitation: return false
        case .rcvDirectEvent(rcvDirectEvent: let rcvDirectEvent):
            switch rcvDirectEvent {
            case .contactDeleted: return false
            case .profileUpdated: return false
            case .groupInvLinkReceived: return true
            }
        case .rcvGroupEvent(rcvGroupEvent: let rcvGroupEvent):
            switch rcvGroupEvent {
            case .groupUpdated: return false
            case .memberConnected: return false
            case .memberAccepted: return false
            case .userAccepted: return false
            case .memberRole: return false
            case .memberBlocked: return false
            case .userRole: return true
            case .userDeleted: return true
            case .groupDeleted: return true
            case .memberAdded: return false
            case .memberLeft: return false
            case .memberDeleted: return false
            case .invitedViaGroupLink: return false
            case .memberCreatedContact: return false
            case .memberProfileUpdated: return false
            case .newMemberPendingReview: return true
            case .msgBadSignature: return false
            }
        case .sndGroupEvent: return false
        case .rcvConnEvent: return false
        case .sndConnEvent: return false
        case .rcvChatFeature: return false
        case .sndChatFeature: return false
        case .rcvChatPreference: return false
        case .sndChatPreference: return false
        case .rcvGroupFeature: return false
        case .sndGroupFeature: return false
        case .rcvChatFeatureRejected: return true
        case .rcvGroupFeatureRejected: return false
        case .sndModerated: return false
        case .rcvModerated: return false
        case .rcvBlocked: return false
        case .sndDirectE2EEInfo: return false
        case .rcvDirectE2EEInfo: return false
        case .sndGroupE2EEInfo: return false
        case .rcvGroupE2EEInfo: return false
        case .chatBanner: return false
        case .invalidJSON: return false
        }
    }

    public var allowAddReaction: Bool {
        meta.itemDeleted == nil && !isLiveDummy && reactions.filter({ $0.userReacted }).count < 3
    }

    public func autoReceiveFile() -> CIFile? {
        if let file = file,
           let mc = content.msgContent,
           privacyAcceptImagesGroupDefault.get(),
           (mc.isImage && file.fileSize <= MAX_IMAGE_SIZE_AUTO_RCV)
            || (mc.isVideo && file.fileSize <= MAX_VIDEO_SIZE_AUTO_RCV)
            || (mc.isVoice && file.fileSize <= MAX_VOICE_SIZE_AUTO_RCV && file.fileStatus != .rcvAccepted) {
            return file
        }
        return nil
    }

    public var encryptedFile: Bool? {
        guard let fileSource = file?.fileSource else { return nil }
        return fileSource.cryptoArgs != nil
    }

    public var memberDisplayName: String? {
        if case let .groupRcv(groupMember) = chatDir {
            switch content {
            case let .rcvGroupEvent(rcvGroupEvent: .memberProfileUpdated(fromProfile, toProfile)):
                toProfile.displayName != fromProfile.displayName || toProfile.fullName != fromProfile.fullName
                ? nil
                : groupMember.chatViewName
            default:
                groupMember.chatViewName
            }
        } else {
            nil
        }
    }

    public var localNote: Bool {
        switch chatDir {
        case .localSnd, .localRcv: return true
        default: return false
        }
    }

    public var messageSigned: Bool {
        switch chatDir {
        case .groupSnd, .groupRcv, .channelRcv: meta.msgVerified?.verified == true
        default: true
        }
    }

    public func memberToModerate(_ chatInfo: ChatInfo) -> (GroupInfo, GroupMember?)? {
        switch (chatInfo, chatDir) {
        case let (.group(groupInfo, _), .groupRcv(groupMember)):
            let m = groupInfo.membership
            return m.memberRole >= .moderator && m.memberRole >= groupMember.memberRole && meta.itemDeleted == nil
                    ? (groupInfo, groupMember)
                    : nil
        case let (.group(groupInfo, _), .groupSnd):
            let m = groupInfo.membership
            return m.memberRole >= .moderator ? (groupInfo, nil) : nil
        case (.group, .channelRcv):
            return nil
        default: return nil
        }
    }

    public var showLocalDelete: Bool {
        switch content {
        case .sndDirectE2EEInfo: return false
        case .rcvDirectE2EEInfo: return false
        case .sndGroupE2EEInfo: return false
        case .rcvGroupE2EEInfo: return false
        case .chatBanner: return false
        default: return true
        }
    }

    public var isReport: Bool {
        switch content {
        case let .sndMsgContent(msgContent), let .rcvMsgContent(msgContent):
            switch msgContent {
            case .report: true
            default: false
            }
        default: false
        }
    }

    public var isActiveReport: Bool {
        isReport && !isDeletedContent && meta.itemDeleted == nil
    }

    public var canBeDeletedForSelf: Bool {
        (content.msgContent != nil && !meta.isLive) || meta.itemDeleted != nil || isDeletedContent || mergeCategory != nil || showLocalDelete
    }

    public var channelIsSender: Bool {
        switch chatDir {
        case .channelRcv: true
        case .groupSnd: meta.showGroupAsSender
        default: false
        }
    }

    public func hasHeaderAboveQuote(layout: ChatLayout) -> Bool {
        isReport || meta.itemDeleted != nil || (layout != .terminal && meta.isLive)
    }

    public func hasQuoteOrHeader(layout: ChatLayout) -> Bool {
        quotedItem != nil || meta.itemForwarded != nil || hasHeaderAboveQuote(layout: layout)
    }

    public func textAtItemTop(layout: ChatLayout) -> Bool {
        let textContent = switch content.msgContent {
        case .text: true
        case .unknown: file == nil
        default: false
        }
        return textContent && !hasQuoteOrHeader(layout: layout)
    }

    public var startsWithHeading: Bool {
        if case .heading = markdownBlocks?.first { true } else { false }
    }

    public func isOneLine(layout: ChatLayout) -> Bool {
        textAtItemTop(layout: layout) && markdownBlocks == nil && !content.text.contains(where: \.isNewline)
    }

    public static func getSample (_ id: Int64, _ dir: CIDirection, _ ts: Date, _ text: String, _ status: CIStatus = .sndNew, quotedItem: CIQuote? = nil, file: CIFile? = nil, itemDeleted: CIDeleted? = nil, itemEdited: Bool = false, itemLive: Bool = false, deletable: Bool = true, editable: Bool = true, priority: Int? = nil) -> ChatItem {
        ChatItem(
            chatDir: dir,
            meta: CIMeta.getSample(id, ts, text, status, itemDeleted: itemDeleted, itemEdited: itemEdited, itemLive: itemLive, deletable: deletable, editable: editable, priority: priority),
            content: .sndMsgContent(msgContent: .text(text)),
            quotedItem: quotedItem,
            file: file
        )
    }

    public static func getVoiceMsgContentSample (id: Int64 = 1, text: String = "", fileName: String = "voice.m4a", fileSize: Int64 = 65536, fileStatus: CIFileStatus = .rcvComplete) -> ChatItem {
        ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(id, .now, text, .rcvRead),
            content: .rcvMsgContent(msgContent: .voice(text: text, duration: 30)),
            quotedItem: nil,
            file: CIFile.getSample(fileName: fileName, fileSize: fileSize, fileStatus: fileStatus)
        )
    }

    public static func getFileMsgContentSample (id: Int64 = 1, text: String = "", fileName: String = "test.txt", fileSize: Int64 = 100, fileStatus: CIFileStatus = .rcvComplete) -> ChatItem {
        ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(id, .now, text, .rcvRead),
            content: .rcvMsgContent(msgContent: .file(text)),
            quotedItem: nil,
            file: CIFile.getSample(fileName: fileName, fileSize: fileSize, fileStatus: fileStatus)
        )
    }

    public static func getDeletedContentSample (_ id: Int64 = 1, dir: CIDirection = .directRcv, _ ts: Date = .now, _ text: String = "this item is deleted", _ status: CIStatus = .rcvRead) -> ChatItem {
        ChatItem(
            chatDir: dir,
            meta: CIMeta.getSample(id, ts, text, status),
            content: .rcvDeleted(deleteMode: .cidmBroadcast),
            quotedItem: nil,
            file: nil
        )
    }

    public static func getIntegrityErrorSample (_ status: CIStatus = .rcvRead, fromMsgId: Int64 = 1, toMsgId: Int64 = 2) -> ChatItem {
        ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, .now, "1 skipped message", status),
            content: .rcvIntegrityError(msgError: .msgSkipped(fromMsgId: fromMsgId, toMsgId: toMsgId)),
            quotedItem: nil,
            file: nil
        )
    }

    public static func getGroupInvitationSample (_ status: CIGroupInvitationStatus = .pending) -> ChatItem {
        ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, .now, "received invitation to join group team as admin", .rcvRead),
            content: .rcvGroupInvitation(groupInvitation: CIGroupInvitation.getSample(status: status), memberRole: .admin),
            quotedItem: nil,
            file: nil
        )
    }

    public static func getGroupEventSample () -> ChatItem {
        ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, .now, "group event text", .rcvRead),
            content: .rcvGroupEvent(rcvGroupEvent: .memberAdded(groupMemberId: 1, profile: Profile.sampleData)),
            quotedItem: nil,
            file: nil
        )
    }

    public static func getChatFeatureSample(_ feature: ChatFeature, _ enabled: FeatureEnabled) -> ChatItem {
        let content = CIContent.rcvChatFeature(feature: feature, enabled: enabled, param: nil)
        return ChatItem(
            chatDir: .directRcv,
            meta: CIMeta.getSample(1, .now, content.text, .rcvRead),
            content: content,
            quotedItem: nil,
            file: nil
        )
    }

    public static func getReportSample(text: String, reason: ReportReason, item: ChatItem, sender: GroupMember? = nil) -> ChatItem {
        let chatDir = if let sender = sender {
            CIDirection.groupRcv(groupMember: sender)
        } else {
            CIDirection.groupSnd
        }

        return ChatItem(
            chatDir: chatDir,
            meta: CIMeta(
                itemId: -2,
                itemTs: .now,
                itemText: "",
                itemStatus: .rcvRead,
                createdAt: .now,
                updatedAt: .now,
                itemDeleted: nil,
                itemEdited: false,
                itemLive: false,
                userMention: false,
                deletable: false,
                editable: false,
                showGroupAsSender: false,
                msgVerified: nil
            ),
            content: .sndMsgContent(msgContent: .report(text: text, reason: reason)),
            quotedItem: CIQuote.getSample(item.id, item.meta.createdAt, item.text, chatDir: item.chatDir),
            file: nil
        )
    }

    public static func deletedItemDummy() -> ChatItem {
        ChatItem(
            chatDir: CIDirection.directRcv,
            meta: CIMeta(
                itemId: -1,
                itemTs: .now,
                itemText: NSLocalizedString("deleted", comment: "deleted chat item"),
                itemStatus: .rcvRead,
                createdAt: .now,
                updatedAt: .now,
                itemDeleted: nil,
                itemEdited: false,
                itemLive: false,
                userMention: false,
                deletable: false,
                editable: false,
                showGroupAsSender: false,
                msgVerified: nil
            ),
            content: .rcvDeleted(deleteMode: .cidmBroadcast),
            quotedItem: nil,
            file: nil
        )
    }

    public static func liveDummy(_ chatType: ChatType) -> ChatItem {
        var item = ChatItem(
            chatDir: chatType == ChatType.direct ? CIDirection.directSnd : CIDirection.groupSnd,
            meta: CIMeta(
                itemId: -2,
                itemTs: .now,
                itemText: "",
                itemStatus: .rcvRead,
                createdAt: .now,
                updatedAt: .now,
                itemDeleted: nil,
                itemEdited: false,
                itemLive: true,
                userMention: false,
                deletable: false,
                editable: false,
                showGroupAsSender: false,
                msgVerified: nil
            ),
            content: .sndMsgContent(msgContent: .text("")),
            quotedItem: nil,
            file: nil
        )
        item.isLiveDummy = true
        return item
    }

    public static func invalidJSON(chatDir: CIDirection?, meta: CIMeta?, json: Data?) -> ChatItem {
        ChatItem(
            chatDir: chatDir ?? .directSnd,
            meta: meta ?? .invalidJSON,
            content: .invalidJSON(json: json),
            quotedItem: nil,
            file: nil
        )
    }
}

public enum CIMergeCategory: Hashable {
    case memberConnected
    case rcvGroupEvent
    case sndGroupEvent
    case sndItemDeleted
    case rcvItemDeleted
    case chatFeature
}

public enum CIDirection: Decodable, Hashable {
    case directSnd
    case directRcv
    case groupSnd
    case groupRcv(groupMember: GroupMember)
    case channelRcv
    case localSnd
    case localRcv

    public var sent: Bool {
        get {
            switch self {
            case .directSnd: return true
            case .directRcv: return false
            case .groupSnd: return true
            case .groupRcv: return false
            case .channelRcv: return false
            case .localSnd: return true
            case .localRcv: return false
            }
        }
    }

    public var groupMemberId: Int64? {
        if case let .groupRcv(groupMember) = self { groupMember.groupMemberId } else { nil }
    }

    public func sameDirection(_ dir: CIDirection) -> Bool {
        switch (self, dir) {
        case let (.groupRcv(m1), .groupRcv(m2)): m1.groupMemberId == m2.groupMemberId
        case (.channelRcv, .channelRcv): true
        default: sent == dir.sent
        }
    }
}

public struct CIMeta: Decodable, Hashable {
    public var itemId: Int64
    public var itemTs: Date
    var itemText: String
    public var itemStatus: CIStatus
    public var sentViaProxy: Bool?
    public var createdAt: Date
    public var updatedAt: Date
    public var itemForwarded: CIForwardedFrom?
    public var itemDeleted: CIDeleted?
    public var itemEdited: Bool
    public var itemTimed: CITimed?
    public var itemLive: Bool?
    public var userMention: Bool
    public var deletable: Bool
    public var editable: Bool
    public var forwardedByMember: Int64?
    public var showGroupAsSender: Bool
    public var msgVerified: MsgVerified?
    public var priority: Int?

    public var timestampText: Text { Text(formatTimestampMeta(itemTs)) }
    public var recent: Bool { updatedAt + 10 > .now }
    public var isLive: Bool { itemLive == true }
    public var silent: Bool { (priority ?? 0) < 0 }
    public var highPriority: Bool { (priority ?? 0) > 0 }
    public var disappearing: Bool { !isRcvNew && itemTimed?.deleteAt != nil }

    public var isRcvNew: Bool {
        if case .rcvNew = itemStatus { return true }
        return false
    }

    public static func getSample(_ id: Int64, _ ts: Date, _ text: String, _ status: CIStatus = .sndNew, itemDeleted: CIDeleted? = nil, itemEdited: Bool = false, itemLive: Bool = false, deletable: Bool = true, editable: Bool = true, priority: Int? = nil) -> CIMeta {
        CIMeta(
            itemId: id,
            itemTs: ts,
            itemText: text,
            itemStatus: status,
            createdAt: ts,
            updatedAt: ts,
            itemDeleted: itemDeleted,
            itemEdited: itemEdited,
            itemLive: itemLive,
            userMention: false,
            deletable: deletable,
            editable: editable,
            showGroupAsSender: false,
            msgVerified: nil,
            priority: priority
        )
    }

    public static var invalidJSON: CIMeta {
        CIMeta(
            itemId: 0,
            itemTs: .now,
            itemText: "invalid JSON",
            itemStatus: .sndNew,
            createdAt: .now,
            updatedAt: .now,
            itemDeleted: nil,
            itemEdited: false,
            itemLive: false,
            userMention: false,
            deletable: false,
            editable: false,
            showGroupAsSender: false,
            msgVerified: nil
        )
    }
}

public struct CITimed: Decodable, Hashable {
    public var ttl: Int
    public var deleteAt: Date?
}

let msgTimeFormat = Date.FormatStyle.dateTime.hour().minute()
let msgDateFormat = Date.FormatStyle.dateTime.day(.twoDigits).month(.twoDigits)
let msgDateYearFormat = Date.FormatStyle.dateTime.day(.twoDigits).month(.twoDigits).year(.twoDigits)

public func formatTimestampText(_ date: Date) -> Text {
    Text(verbatim: date.formatted(
        recent(date)
        ? msgTimeFormat
        : Calendar.current.isDate(date, equalTo: .now, toGranularity: .year)
        ? msgDateFormat
        : msgDateYearFormat
    ))
}

public func formatTimestampMeta(_ date: Date) -> String {
    date.formatted(date: .omitted, time: .shortened)
}

private func recent(_ date: Date) -> Bool {
    let now = Date()
    let calendar = Calendar.current

    guard let previousDay = calendar.date(byAdding: DateComponents(day: -1), to: now),
          let previousDay18 = calendar.date(bySettingHour: 18, minute: 0, second: 0, of: previousDay),
          let currentDay00 = calendar.date(bySettingHour: 0, minute: 0, second: 0, of: now),
          let currentDay12 = calendar.date(bySettingHour: 12, minute: 0, second: 0, of: now) else {
        return false
    }

    let isSameDay = calendar.isDate(date, inSameDayAs: now)
    return isSameDay || (now < currentDay12 && date >= previousDay18 && date < currentDay00)
}

public enum CIStatus: Decodable, Hashable {
    case sndNew
    case sndSent(sndProgress: SndCIStatusProgress)
    case sndRcvd(msgRcptStatus: MsgReceiptStatus, sndProgress: SndCIStatusProgress)
    case sndErrorAuth
    case sndError(agentError: SndError)
    case sndWarning(agentError: SndError)
    case rcvNew
    case rcvRead
    case invalid(text: String)

    public var id: String {
        switch self {
        case .sndNew: return "sndNew"
        case .sndSent: return "sndSent"
        case .sndRcvd: return "sndRcvd"
        case .sndErrorAuth: return "sndErrorAuth"
        case .sndError: return "sndError"
        case .sndWarning: return "sndWarning"
        case .rcvNew: return "rcvNew"
        case .rcvRead: return "rcvRead"
        case .invalid: return "invalid"
        }
    }

    public var sent: Bool {
        switch self {
        case .sndNew: true
        case .sndSent: true
        case .sndRcvd: true
        case .sndErrorAuth: true
        case .sndError: true
        case .sndWarning: true
        case .rcvNew: false
        case .rcvRead: false
        case .invalid: false
        }
    }

    // as in corresponds to SENT response from agent, opposed to `sent` which means snd status
    public var isSent: Bool {
        switch self {
        case .sndNew: false
        case .sndSent: true
        case .sndRcvd: false
        case .sndErrorAuth: true
        case .sndError: true
        case .sndWarning: true
        case .rcvNew: false
        case .rcvRead: false
        case .invalid: false
        }
    }

    public func statusIcon(_ metaColor: Color, _ paleMetaColor: Color, _ primaryColor: Color = .accentColor, highPriority: Bool) -> (Image, Color)? {
        switch self {
        case .sndNew: nil
        case let .sndSent(sndProgress):
            (Image("checkmark.wide"),  sndProgress == .partial ? paleMetaColor : metaColor)
        case let .sndRcvd(msgRcptStatus, sndProgress):
            switch msgRcptStatus {
            case .ok: (Image("checkmark.2"), sndProgress == .partial ? paleMetaColor : metaColor)
            case .badMsgHash: (Image("checkmark.2"), .red)
            }
        case .sndErrorAuth: (Image(systemName: "multiply"), .red)
        case .sndError: (Image(systemName: "multiply"), .red)
        case .sndWarning: (Image(systemName: "exclamationmark.triangle.fill"), .orange)
        case .rcvNew: (Image(systemName: highPriority ? "bell.fill" : "circlebadge.fill"), primaryColor)
        case .rcvRead: highPriority ? (Image(systemName: "bell.fill"), metaColor) : nil
        case .invalid: (Image(systemName: "questionmark"), metaColor)
        }
    }

    public var statusInfo: (String, String)? {
        switch self {
        case .sndNew: return nil
        case .sndSent: return nil
        case .sndRcvd: return nil
        case .sndErrorAuth: return (
                NSLocalizedString("Message delivery error", comment: "item status text"),
                NSLocalizedString("Most likely this connection is deleted.", comment: "item status description")
            )
        case let .sndError(agentError): return (
                NSLocalizedString("Message delivery error", comment: "item status text"),
                agentError.errorInfo
            )
        case let .sndWarning(agentError): return (
                NSLocalizedString("Message delivery warning", comment: "item status text"),
                agentError.errorInfo
            )
        case .rcvNew: return nil
        case .rcvRead: return nil
        case let .invalid(text): return (
                NSLocalizedString("Invalid status", comment: "item status text"),
                text
            )
        }
    }

    public var isSndRcvd: Bool {
        switch self {
        case .sndRcvd: return true
        default: return false
        }
    }
}

public func unreadCountChange(_ prevItem: ChatItem, _ cItem: ChatItem, _ counted: (ChatItem) -> Bool) -> Int {
    (counted(cItem) ? 1 : 0) - (counted(prevItem) ? 1 : 0)
}

public func shouldKeepOldSndCIStatus(oldStatus: CIStatus, newStatus: CIStatus) -> Bool {
    switch (oldStatus, newStatus) {
    case (.sndRcvd, let new) where !new.isSndRcvd:
        return true
    case (let old, .sndNew) where old.isSent:
        return true
    default:
        return false
    }
}

public enum SndError: Decodable, Hashable {
    case auth
    case quota
    case expired
    case relay(srvError: SrvError)
    case proxy(proxyServer: String, srvError: SrvError)
    case proxyRelay(proxyServer: String, srvError: SrvError)
    case other(sndError: String)

      public var errorInfo: String {
        switch self {
        case .auth: NSLocalizedString("Wrong key or unknown connection - most likely this connection is deleted.", comment: "snd error text")
        case .quota: NSLocalizedString("Capacity exceeded - recipient did not receive previously sent messages.", comment: "snd error text")
        case .expired: NSLocalizedString("Network issues - message expired after many attempts to send it.", comment: "snd error text")
        case let .relay(srvError): String.localizedStringWithFormat(NSLocalizedString("Destination server error: %@", comment: "snd error text"), srvError.errorInfo)
        case let .proxy(proxyServer, srvError): String.localizedStringWithFormat(NSLocalizedString("Forwarding server: %@\nError: %@", comment: "snd error text"), proxyServer, srvError.errorInfo)
        case let .proxyRelay(proxyServer, srvError): String.localizedStringWithFormat(NSLocalizedString("Forwarding server: %@\nDestination server error: %@", comment: "snd error text"), proxyServer, srvError.errorInfo)
        case let .other(sndError): String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: "snd error text"), sndError)
        }
    }
}

public enum SrvError: Decodable, Hashable {
    case host
    case version
    case other(srvError: String)

    var id: String {
        switch self {
        case .host: return "host"
        case .version: return "version"
        case let .other(srvError): return "other \(srvError)"
        }
    }

    public var errorInfo: String {
        switch self {
        case .host: NSLocalizedString("Server address is incompatible with network settings.", comment: "srv error text.")
        case .version: NSLocalizedString("Server version is incompatible with network settings.", comment: "srv error text")
        case let .other(srvError): srvError
        }
    }
}

public enum MsgReceiptStatus: String, Decodable, Hashable {
    case ok
    case badMsgHash
}

public enum SndCIStatusProgress: String, Decodable, Hashable {
    case partial
    case complete
}

public enum GroupSndStatus: Decodable, Hashable {
    case new
    case forwarded
    case inactive
    case sent
    case rcvd(msgRcptStatus: MsgReceiptStatus)
    case error(agentError: SndError)
    case warning(agentError: SndError)
    case invalid(text: String)

    public func statusIcon(_ metaColor: Color, _ primaryColor: Color = .accentColor) -> (Image, Color) {
        switch self {
        case .new: (Image(systemName: "ellipsis"), metaColor)
        case .forwarded: (Image(systemName: "chevron.forward.2"), metaColor)
        case .inactive: (Image(systemName: "person.badge.minus"), metaColor)
        case .sent: (Image("checkmark.wide"), metaColor)
        case let .rcvd(msgRcptStatus):
            switch msgRcptStatus {
            case .ok: (Image("checkmark.2"), metaColor)
            case .badMsgHash: (Image("checkmark.2"), .red)
            }
        case .error: (Image(systemName: "multiply"), .red)
        case .warning: (Image(systemName: "exclamationmark.triangle.fill"), .orange)
        case .invalid: (Image(systemName: "questionmark"), metaColor)
        }
    }

    public var statusInfo: (String, String)? {
        switch self {
        case .new: return nil
        case .forwarded: return (
                NSLocalizedString("Message forwarded", comment: "item status text"),
                NSLocalizedString("No direct connection yet, message is forwarded by admin.", comment: "item status description")
            )
        case .inactive: return (
                NSLocalizedString("Member inactive", comment: "item status text"),
                NSLocalizedString("Message may be delivered later if member becomes active.", comment: "item status description")
            )
        case .sent: return nil
        case .rcvd: return nil
        case let .error(agentError): return (
                NSLocalizedString("Message delivery error", comment: "item status text"),
                agentError.errorInfo
            )
        case let .warning(agentError): return (
                NSLocalizedString("Message delivery warning", comment: "item status text"),
                agentError.errorInfo
            )
        case let .invalid(text): return (
                NSLocalizedString("Invalid status", comment: "item status text"),
                text
            )
        }
    }
}

public enum CIDeleted: Decodable, Hashable {
    case deleted(deletedTs: Date?)
    case blocked(deletedTs: Date?)
    case blockedByAdmin(deletedTs: Date?)
    case moderated(deletedTs: Date?, byGroupMember: GroupMember)

    var id: String {
        switch self {
        case .deleted: return  "deleted"
        case .blocked: return  "blocked"
        case .blockedByAdmin: return "blocked by admin"
        case .moderated: return "moderated"
        }
    }
}

public enum MsgDirection: String, Decodable, Hashable {
    case rcv = "rcv"
    case snd = "snd"
}

public enum CIForwardedFrom: Decodable, Hashable {
    case unknown
    case contact(chatName: String, msgDir: MsgDirection, contactId: Int64?, chatItemId: Int64?)
    case group(chatName: String, msgDir: MsgDirection, groupId: Int64?, chatItemId: Int64?, memberId: String?, sharedMsgId_: String?, groupType: GroupType?)
    case groupLink(chatName: String, msgDir: MsgDirection, groupLink: String, publicGroupId: String, memberId: String?, sharedMsgId: String, groupType: GroupType?)

    public var chatName: String {
        switch self {
        case .unknown: ""
        case let .contact(chatName, _, _, _): chatName
        case let .group(chatName, _, _, _, _, _, _): chatName
        case let .groupLink(chatName, _, _, _, _, _, _): chatName
        }
    }

    public var chatTypeApiIdMsgId: (ChatType, Int64, ChatItem.ID?)? {
        switch self {
        case .unknown: nil
        case let .contact(_, _, contactId, msgId):
            if let contactId {
                (ChatType.direct, contactId, msgId)
            } else { nil }
        case let .group(_, _, groupId, msgId, _, _, _):
            if let groupId {
                (ChatType.group, groupId, msgId)
            } else { nil }
        case .groupLink: nil
        }
    }

    public var sourceGroupLink: String? {
        switch self {
        case let .groupLink(_, _, groupLink, _, _, _, _): groupLink
        default: nil
        }
    }

    public func text(_ chatType: ChatType) -> LocalizedStringKey {
        chatType == .local ? "saved" : "forwarded"
    }
}

public enum CIDeleteMode: String, Decodable, Hashable {
    case cidmBroadcast = "broadcast"
    case cidmInternal = "internal"
    case cidmInternalMark = "internalMark"
    case cidmHistory = "history"
}

protocol ItemContent {
    var text: String { get }
}

public enum CIContent: Decodable, ItemContent, Hashable {
    case sndMsgContent(msgContent: MsgContent)
    case rcvMsgContent(msgContent: MsgContent)
    case sndDeleted(deleteMode: CIDeleteMode) // legacy - since v4.3.0 itemDeleted field is used
    case rcvDeleted(deleteMode: CIDeleteMode) // legacy - since v4.3.0 itemDeleted field is used
    case sndCall(status: CICallStatus, duration: Int)
    case rcvCall(status: CICallStatus, duration: Int)
    case rcvIntegrityError(msgError: MsgErrorType)
    case rcvDecryptionError(msgDecryptError: MsgDecryptError, msgCount: UInt32)
    case rcvMsgError(rcvMsgError: RcvMsgError)
    case rcvGroupInvitation(groupInvitation: CIGroupInvitation, memberRole: GroupMemberRole)
    case sndGroupInvitation(groupInvitation: CIGroupInvitation, memberRole: GroupMemberRole)
    case rcvDirectEvent(rcvDirectEvent: RcvDirectEvent)
    case rcvGroupEvent(rcvGroupEvent: RcvGroupEvent)
    case sndGroupEvent(sndGroupEvent: SndGroupEvent)
    case rcvConnEvent(rcvConnEvent: RcvConnEvent)
    case sndConnEvent(sndConnEvent: SndConnEvent)
    case rcvChatFeature(feature: ChatFeature, enabled: FeatureEnabled, param: Int?)
    case sndChatFeature(feature: ChatFeature, enabled: FeatureEnabled, param: Int?)
    case rcvChatPreference(feature: ChatFeature, allowed: FeatureAllowed, param: Int?)
    case sndChatPreference(feature: ChatFeature, allowed: FeatureAllowed, param: Int?)
    case rcvGroupFeature(groupFeature: GroupFeature, preference: GroupPreference, param: Int?, memberRole_: GroupMemberRole?)
    case sndGroupFeature(groupFeature: GroupFeature, preference: GroupPreference, param: Int?, memberRole_: GroupMemberRole?)
    case rcvChatFeatureRejected(feature: ChatFeature)
    case rcvGroupFeatureRejected(groupFeature: GroupFeature)
    case sndModerated
    case rcvModerated
    case rcvBlocked
    case sndDirectE2EEInfo(e2eeInfo: E2EEInfo)
    case rcvDirectE2EEInfo(e2eeInfo: E2EEInfo)
    case sndGroupE2EEInfo(e2eeInfo: E2EEInfo)
    case rcvGroupE2EEInfo(e2eeInfo: E2EEInfo)
    case chatBanner
    case invalidJSON(json: Data?)

    public var text: String { text(isChannel: false) }

    public func text(isChannel: Bool) -> String {
        switch self {
        case let .sndMsgContent(mc): return mc.text
        case let .rcvMsgContent(mc): return mc.text
        case .sndDeleted: return NSLocalizedString("deleted", comment: "deleted chat item")
        case .rcvDeleted: return NSLocalizedString("deleted", comment: "deleted chat item")
        case let .sndCall(status, duration): return status.text(duration)
        case let .rcvCall(status, duration): return status.text(duration)
        case let .rcvIntegrityError(msgError): return msgError.text
        case let .rcvDecryptionError(msgDecryptError, _): return msgDecryptError.text
        case let .rcvMsgError(rcvMsgError): return rcvMsgError.text
        case let .rcvGroupInvitation(groupInvitation, _): return groupInvitation.text
        case let .sndGroupInvitation(groupInvitation, _): return groupInvitation.text
        case let .rcvDirectEvent(rcvDirectEvent): return rcvDirectEvent.text
        case let .rcvGroupEvent(rcvGroupEvent): return rcvGroupEvent.text(isChannel: isChannel)
        case let .sndGroupEvent(sndGroupEvent): return sndGroupEvent.text(isChannel: isChannel)
        case let .rcvConnEvent(rcvConnEvent): return rcvConnEvent.text
        case let .sndConnEvent(sndConnEvent): return sndConnEvent.text
        case let .rcvChatFeature(feature, enabled, param): return CIContent.featureText(feature, enabled.text, param)
        case let .sndChatFeature(feature, enabled, param): return CIContent.featureText(feature, enabled.text, param)
        case let .rcvChatPreference(feature, allowed, param): return CIContent.preferenceText(feature, allowed, param)
        case let .sndChatPreference(feature, allowed, param): return CIContent.preferenceText(feature, allowed, param)
        case let .rcvGroupFeature(feature, preference, param, role): return CIContent.featureText(feature, preference.enable.text, param, role)
        case let .sndGroupFeature(feature, preference, param, role): return CIContent.featureText(feature, preference.enable.text, param, role)
        case let .rcvChatFeatureRejected(feature): return String.localizedStringWithFormat("%@: received, prohibited", feature.text)
        case let .rcvGroupFeatureRejected(groupFeature): return String.localizedStringWithFormat("%@: received, prohibited", groupFeature.text)
        case .sndModerated: return NSLocalizedString("moderated", comment: "moderated chat item")
        case .rcvModerated: return NSLocalizedString("moderated", comment: "moderated chat item")
        case .rcvBlocked: return NSLocalizedString("blocked by admin", comment: "blocked chat item")
        case let .sndDirectE2EEInfo(e2eeInfo): return directE2EEInfoStr(e2eeInfo)
        case let .rcvDirectE2EEInfo(e2eeInfo): return directE2EEInfoStr(e2eeInfo)
        case let .sndGroupE2EEInfo(e2eeInfo): return groupE2EEInfoStr(e2eeInfo)
        case let .rcvGroupE2EEInfo(e2eeInfo): return groupE2EEInfoStr(e2eeInfo)
        case .chatBanner: return ""
        case .invalidJSON: return NSLocalizedString("invalid data", comment: "invalid chat item")
        }
    }

    private func directE2EEInfoStr(_ e2eeInfo: E2EEInfo) -> String {
        e2eeInfo.pqEnabled == true
        ? NSLocalizedString("This chat is protected by quantum resistant end-to-end encryption.", comment: "E2EE info chat item")
        : e2eeInfoNoPQStr
    }

    private func groupE2EEInfoStr(_ e2eeInfo: E2EEInfo) -> String {
        e2eeInfo.public == true
        ? NSLocalizedString("Messages in this channel are not end-to-end encrypted. Chat relays can see these messages.", comment: "E2EE info chat item")
        : e2eeInfoNoPQStr
    }

    private var e2eeInfoNoPQStr: String {
        NSLocalizedString("This chat is protected by end-to-end encryption.", comment: "E2EE info chat item")
    }

    static func featureText(_ feature: Feature, _ enabled: String, _ param: Int?, _ role: GroupMemberRole? = nil) -> String {
        (
            feature.hasParam
            ? "\(feature.text): \(timeText(param))"
            : "\(feature.text): \(enabled)"
        ) +
        (
            feature.hasRole && role != nil
            ? " (\(roleText(role)))"
            : ""
        )
    }

    private static func roleText(_ role: GroupMemberRole?) -> String {
        switch role {
        case .owner: NSLocalizedString("owners", comment: "feature role")
        case .admin: NSLocalizedString("admins", comment: "feature role")
        default: NSLocalizedString("all members", comment: "feature role")
        }
    }

    public static func preferenceText(_ feature: Feature, _ allowed: FeatureAllowed, _ param: Int?) -> String {
        allowed != .no && feature.hasParam && param != nil
        ? String.localizedStringWithFormat(NSLocalizedString("offered %@: %@", comment: "feature offered item"), feature.text, timeText(param))
        : allowed != .no
        ? String.localizedStringWithFormat(NSLocalizedString("offered %@", comment: "feature offered item"), feature.text)
        : String.localizedStringWithFormat(NSLocalizedString("cancelled %@", comment: "feature offered item"), feature.text)
    }

    public var msgContent: MsgContent? {
        get {
            switch self {
            case let .sndMsgContent(mc): return mc
            case let .rcvMsgContent(mc): return mc
            default: return nil
            }
        }
    }

    public var hasMsgContent: Bool {
        if let mc = msgContent {
            !mc.text.trimmingCharacters(in: .whitespacesAndNewlines).isEmpty
        } else {
            false
        }
    }

    public var showMemberName: Bool {
        switch self {
        case .rcvMsgContent: return true
        case .rcvDeleted: return true
        case .rcvCall: return true
        case .rcvIntegrityError: return true
        case .rcvDecryptionError: return true
        case .rcvMsgError: return true
        case .rcvGroupInvitation: return true
        case .rcvModerated: return true
        case .rcvBlocked: return true
        case .invalidJSON: return true
        default: return false
        }
    }

    public var hasTerminalSender: Bool {
        switch self {
        case .sndMsgContent, .sndDeleted, .sndCall, .sndGroupInvitation, .sndModerated: true
        default: showMemberName
        }
    }

    public var isSndCall: Bool {
        switch self {
        case .sndCall: return true
        default: return false
        }
    }
}

public enum MsgDecryptError: String, Decodable, Hashable {
    case ratchetHeader
    case tooManySkipped
    case ratchetEarlier
    case other
    case ratchetSync

    var text: String {
        switch self {
        case .ratchetHeader: return NSLocalizedString("Permanent decryption error", comment: "message decrypt error item")
        case .tooManySkipped: return NSLocalizedString("Permanent decryption error", comment: "message decrypt error item")
        case .ratchetEarlier: return NSLocalizedString("Decryption error", comment: "message decrypt error item")
        case .other: return NSLocalizedString("Decryption error", comment: "message decrypt error item")
        case .ratchetSync: return NSLocalizedString("Encryption re-negotiation error", comment: "message decrypt error item")
        }
    }
}

public struct CIQuote: Decodable, ItemContent, Hashable {
    public var chatDir: CIDirection?
    public var itemId: Int64?
    var sharedMsgId: String? = nil
    public var sentAt: Date
    public var content: MsgContent
    public var formattedText: [FormattedText]?
    public var markdownBlocks: [MarkdownBlock]?
    public var text: String {
        switch (content.text, content) {
        case let ("", .voice(_, duration)): return durationText(duration)
        default: return content.text
        }
    }
    public func getSender(_ membership: GroupMember?) -> String? {
        switch (chatDir) {
        case .directSnd: return "you"
        case .directRcv: return nil
        case .groupSnd: return membership?.displayName ?? "you"
        case let .groupRcv(member): return member.displayName
        case .channelRcv: return nil
        case .localSnd: return "you"
        case .localRcv: return nil
        case nil: return nil
        }
    }

    public static func getSample(_ itemId: Int64?, _ sentAt: Date, _ text: String, chatDir: CIDirection?, image: String? = nil) -> CIQuote {
        let mc: MsgContent
        if let image = image {
            mc = .image(text: text, image: image)
        } else {
            mc = .text(text)
        }
        return CIQuote(chatDir: chatDir, itemId: itemId, sentAt: sentAt, content: mc)
    }
}

public struct CIReactionCount: Decodable, Hashable {
    public var reaction: MsgReaction
    public var userReacted: Bool
    public var totalReacted: Int
}

public enum MsgReaction: Hashable, Identifiable {
    case emoji(emoji: MREmojiChar)
    case unknown(type: String)

    public var text: String {
        switch self {
        case let .emoji(emoji):
            switch emoji {
            case .heart: return "❤️"
            default: return emoji.rawValue
            }
        case .unknown: return "?"
        }
    }

    public static var values: [MsgReaction] = MREmojiChar.allCases.map { .emoji(emoji: $0) }

    enum CodingKeys: String, CodingKey {
        case type
        case emoji
    }

    public var id: String {
        switch self {
        case let .emoji(emoji): emoji.rawValue
        case let .unknown(unknown): unknown
        }
    }
}

public enum MREmojiChar: String, Codable, CaseIterable, Hashable {
    case thumbsup = "👍"
    case thumbsdown = "👎"
    case smile = "😀"
    case laugh = "😂"
    case sad = "😢"
    case heart = "❤"
    case launch = "🚀"
    case check = "✅"
}

extension MsgReaction: Decodable {
    public init(from decoder: Decoder) throws {
        do {
            let container = try decoder.container(keyedBy: CodingKeys.self)
            let type = try container.decode(String.self, forKey: CodingKeys.type)
            switch type {
            case "emoji":
                do {
                    let emoji = try container.decode(MREmojiChar.self, forKey: CodingKeys.emoji)
                    self = .emoji(emoji: emoji)
                } catch {
                    self = .unknown(type: "emoji")
                }
            default:
                self = .unknown(type: type)
            }
        } catch {
            self = .unknown(type: "")
        }
    }
}

extension MsgReaction: Encodable {
    public func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        switch self {
        case let .emoji(emoji):
            try container.encode("emoji", forKey: .type)
            try container.encode(emoji, forKey: .emoji)
        // TODO use original JSON and type
        case let .unknown(type):
            try container.encode(type, forKey: .type)
        }
    }
}

// set by the core when the file is above the size the sender's badge allows; badgeStatus is nil when no proof was sent
public struct FileProhibited: Decodable, Hashable {
    public var maxSize: Int64
    public var badgeStatus: BadgeStatus?

    public init(maxSize: Int64, badgeStatus: BadgeStatus?) {
        self.maxSize = maxSize
        self.badgeStatus = badgeStatus
    }
}

public struct CIFile: Decodable, Hashable {
    public var fileId: Int64
    public var fileName: String
    public var fileSize: Int64
    public var fileSource: CryptoFile?
    public var fileStatus: CIFileStatus
    public var fileProtocol: FileProtocol
    public var fileExpires: Date? = nil
    public var fileProhibited: FileProhibited? = nil

    public static func getSample(fileId: Int64 = 1, fileName: String = "test.txt", fileSize: Int64 = 100, filePath: String? = "test.txt", fileStatus: CIFileStatus = .rcvComplete) -> CIFile {
        let f: CryptoFile?
        if let filePath = filePath {
            f = CryptoFile.plain(filePath)
        } else {
            f = nil
        }
        return CIFile(fileId: fileId, fileName: fileName, fileSize: fileSize, fileSource: f, fileStatus: fileStatus, fileProtocol: .xftp)
    }

    public var loaded: Bool {
        get {
            switch self.fileStatus {
            case .sndStored: return true
            case .sndTransfer: return true
            case .sndComplete: return true
            case .sndCancelled: return true
            case .sndError: return true
            case .sndWarning: return true
            case .rcvInvitation: return false
            case .rcvAccepted: return false
            case .rcvTransfer: return false
            case .rcvAborted: return false
            case .rcvCancelled: return false
            case .rcvComplete: return true
            case .rcvError: return false
            case .rcvWarning: return false
            case .invalid: return false
            }
        }
    }

    public var expired: Bool {
        if let fileExpires { fileExpires < Date.now } else { false }
    }

    public var cancelAction: CancelAction? {
        get {
            switch self.fileStatus {
            case .sndStored: return sndCancelAction
            case .sndTransfer: return sndCancelAction
            case .sndComplete:
                if self.fileProtocol == .xftp {
                    return revokeCancelAction
                } else {
                    return nil
                }
            case .sndCancelled: return nil
            case .sndError: return nil
            case .sndWarning: return sndCancelAction
            case .rcvInvitation: return nil
            case .rcvAccepted: return rcvCancelAction
            case .rcvTransfer: return rcvCancelAction
            case .rcvAborted: return nil
            case .rcvCancelled: return nil
            case .rcvComplete: return nil
            case .rcvWarning: return rcvCancelAction
            case .rcvError: return nil
            case .invalid: return nil
            }
        }
    }

    public var showStatusIconInSmallView: Bool {
        get {
            switch fileStatus {
            case .sndStored: fileProtocol != .local
            case .sndTransfer: true
            case .sndComplete: false
            case .sndCancelled: true
            case .sndError: true
            case .sndWarning: true
            case .rcvInvitation: expired
            case .rcvAccepted: true
            case .rcvTransfer: true
            case .rcvAborted: true
            case .rcvCancelled: true
            case .rcvComplete: false
            case .rcvError: true
            case .rcvWarning: true
            case .invalid: true
            }
        }
    }
}

// Spec: spec/services/files.md#CryptoFile
public struct CryptoFile: Codable, Hashable {
    public var filePath: String // the name of the file, not a full path
    public var cryptoArgs: CryptoFileArgs?

    public init(filePath: String, cryptoArgs: CryptoFileArgs?) {
        self.filePath = filePath
        self.cryptoArgs = cryptoArgs
    }

    public static func plain(_ f: String) -> CryptoFile {
        CryptoFile(filePath: f, cryptoArgs: nil)
    }

    private func decryptToTmpFile(_ filesToDelete: inout Set<URL>) async -> URL? {
        if let cfArgs = cryptoArgs {
            let url = getAppFilePath(filePath)
            let tempUrl = getTempFilesDirectory().appendingPathComponent(filePath)
            _ = filesToDelete.insert(tempUrl)
            do {
                try decryptCryptoFile(fromPath: url.path, cryptoArgs: cfArgs, toPath: tempUrl.path)
                return tempUrl
            } catch {
                logger.error("Error decrypting file: \(error.localizedDescription)")
            }
        }
        return nil
    }

   public func decryptedGet() -> URL? {
        let decrypted = CryptoFile.decryptedUrls[filePath]
        return if let decrypted = decrypted, FileManager.default.fileExists(atPath: decrypted.path) { decrypted } else { nil }
    }

    public func decryptedGetOrCreate(_ filesToDelete: inout Set<URL>) async -> URL? {
        if let decrypted = decryptedGet() {
            return decrypted
        } else if let decrypted = await decryptToTmpFile(&filesToDelete) {
            CryptoFile.decryptedUrls[filePath] = decrypted
            return decrypted
        } else {
            return nil
        }
    }

    static var decryptedUrls = Dictionary<String, URL>()
}

// Spec: spec/services/files.md#CryptoFileArgs
public struct CryptoFileArgs: Codable, Hashable {
    public var fileKey: String
    public var fileNonce: String
}

public struct CancelAction: Hashable {
    public var uiAction: String
    public var alert: AlertInfo
}

public struct AlertInfo: Hashable {
    public var title: LocalizedStringKey
    public var message: LocalizedStringKey
    public var confirm: LocalizedStringKey
}

extension LocalizedStringKey: Hashable {
    public func hash(into hasher: inout Hasher) {
        hasher.combine("\(self)")
    }
}

private var sndCancelAction = CancelAction(
    uiAction: NSLocalizedString("Stop file", comment: "cancel file action"),
    alert: AlertInfo(
        title: "Stop sending file?",
        message: "Sending file will be stopped.",
        confirm: "Stop"
    )
)

private var revokeCancelAction = CancelAction(
    uiAction: NSLocalizedString("Revoke file", comment: "cancel file action"),
    alert: AlertInfo(
        title: "Revoke file?",
        message: "File will be deleted from servers.",
        confirm: "Revoke"
    )
)

private var rcvCancelAction = CancelAction(
    uiAction: NSLocalizedString("Stop file", comment: "cancel file action"),
    alert: AlertInfo(
        title: "Stop receiving file?",
        message: "Receiving file will be stopped.",
        confirm: "Stop"
    )
)

public enum FileProtocol: String, Decodable, Hashable {
    case smp = "smp"
    case xftp = "xftp"
    case local = "local"
}

public enum CIFileStatus: Decodable, Equatable, Hashable {
    case sndStored
    case sndTransfer(sndProgress: Int64, sndTotal: Int64)
    case sndComplete
    case sndCancelled
    case sndError(sndFileError: FileError)
    case sndWarning(sndFileError: FileError)
    case rcvInvitation
    case rcvAccepted
    case rcvTransfer(rcvProgress: Int64, rcvTotal: Int64)
    case rcvAborted
    case rcvComplete
    case rcvCancelled
    case rcvError(rcvFileError: FileError)
    case rcvWarning(rcvFileError: FileError)
    case invalid(text: String)

    public var id: String {
        switch self {
        case .sndStored: return "sndStored"
        case let .sndTransfer(sndProgress, sndTotal): return "sndTransfer \(sndProgress) \(sndTotal)"
        case .sndComplete: return "sndComplete"
        case .sndCancelled: return "sndCancelled"
        case let .sndError(sndFileError): return "sndError \(sndFileError)"
        case let .sndWarning(sndFileError): return "sndWarning \(sndFileError)"
        case .rcvInvitation: return "rcvInvitation"
        case .rcvAccepted: return "rcvAccepted"
        case let .rcvTransfer(rcvProgress, rcvTotal): return "rcvTransfer \(rcvProgress) \(rcvTotal)"
        case .rcvAborted: return "rcvAborted"
        case .rcvComplete: return "rcvComplete"
        case .rcvCancelled: return "rcvCancelled"
        case let .rcvError(rcvFileError): return "rcvError \(rcvFileError)"
        case let .rcvWarning(rcvFileError): return "rcvWarning \(rcvFileError)"
        case .invalid: return "invalid"
        }
    }
}

public enum FileError: Decodable, Equatable, Hashable {
    case auth
    case blocked(server: String, blockInfo: BlockingInfo)
    case noFile
    case relay(srvError: SrvError)
    case other(fileError: String)

    var id: String {
        switch self {
        case .auth: return "auth"
        case let .blocked(srv, info): return "blocked \(srv) \(info)"
        case .noFile: return "noFile"
        case let .relay(srvError): return "relay \(srvError)"
        case let .other(fileError): return "other \(fileError)"
        }
    }

    public var errorInfo: String {
        switch self {
        case .auth: NSLocalizedString("Wrong key or unknown file chunk address - most likely file is deleted.", comment: "file error text")
        case let .blocked(_, info): String.localizedStringWithFormat(NSLocalizedString("File is blocked by server operator:\n%@.", comment: "file error text"), info.reason.text)
        case .noFile: NSLocalizedString("File not found - most likely file was deleted or cancelled.", comment: "file error text")
        case let .relay(srvError): String.localizedStringWithFormat(NSLocalizedString("File server error: %@", comment: "file error text"), srvError.errorInfo)
        case let .other(fileError): String.localizedStringWithFormat(NSLocalizedString("Error: %@", comment: "file error text"), fileError)
        }
    }

    public var moreInfoButton: (label: LocalizedStringKey, link: URL)? {
        switch self {
        case .blocked: ("How it works", contentModerationPostLink)
        default: nil
        }
    }
}

public enum MsgContent: Equatable, Hashable {
    case text(String)
    case link(text: String, preview: LinkPreview)
    case image(text: String, image: String)
    case video(text: String, image: String, duration: Int)
    case voice(text: String, duration: Int)
    case file(String)
    case report(text: String, reason: ReportReason)
    case chat(text: String, chatLink: MsgChatLink, ownerSig: LinkOwnerSig?)
    // TODO include original JSON, possibly using https://github.com/zoul/generic-json-swift
    case unknown(type: String, text: String)

    public var chatLinkStr: String? {
        if case let .chat(_, chatLink, _) = self { chatLink.connLinkStr } else { nil }
    }

    public var text: String {
        switch self {
        case let .text(text): return text
        case let .link(text, _): return text
        case let .image(text, _): return text
        case let .video(text, _, _): return text
        case let .voice(text, _): return text
        case let .file(text): return text
        case let .report(text, _): return text
        case let .chat(text, _, _): return text
        case let .unknown(_, text): return text
        }
    }

    public var isText: Bool {
        switch self {
        case .text: return true
        default: return false
        }
    }

    public var isVoice: Bool {
        switch self {
        case .voice: return true
        default: return false
        }
    }

    public var isImage: Bool {
        switch self {
        case .image: return true
        default: return false
        }
    }

    public var isVideo: Bool {
        switch self {
        case .video: return true
        default: return false
        }
    }

    public var isImageOrVideo: Bool {
        switch self {
        case .image: true
        case .video: true
        default: false
        }
    }

    public var isMediaOrFileAttachment: Bool {
        switch self {
        case .image: true
        case .video: true
        case .file: true
        default: false
        }
    }

    @inline(__always)
    public var cmdString: String {
        "json \(encodeJSON(self))"
    }

    enum CodingKeys: String, CodingKey {
        case type
        case text
        case preview
        case image
        case duration
        case reason
        case chatLink
        case ownerSig
    }

    public static func == (lhs: MsgContent, rhs: MsgContent) -> Bool {
        switch (lhs, rhs) {
        case let (.text(lt), .text(rt)): return lt == rt
        case let (.link(lt, lp), .link(rt, rp)): return lt == rt && lp == rp
        case let (.image(lt, li), .image(rt, ri)): return lt == rt && li == ri
        case let (.video(lt, li, ld), .video(rt, ri, rd)): return lt == rt && li == ri && ld == rd
        case let (.voice(lt, ld), .voice(rt, rd)): return lt == rt && ld == rd
        case let (.file(lf), .file(rf)): return lf == rf
        case let (.report(lt, lr), .report(rt, rr)): return lt == rt && lr == rr
        case let (.chat(lt, ll, ls), .chat(rt, rl, rs)): return lt == rt && ll == rl && ls == rs
        case let (.unknown(lType, lt), .unknown(rType, rt)): return lType == rType && lt == rt
        default: return false
        }
    }
}

extension MsgContent: Decodable {
    public init(from decoder: Decoder) throws {
        do {
            let container = try decoder.container(keyedBy: CodingKeys.self)
            let type = try container.decode(String.self, forKey: CodingKeys.type)
            switch type {
            case "text":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                self = .text(text)
            case "link":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                let preview = try container.decode(LinkPreview.self, forKey: CodingKeys.preview)
                self = .link(text: text, preview: preview)
            case "image":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                let image = try container.decode(String.self, forKey: CodingKeys.image)
                self = .image(text: text, image: image)
            case "video":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                let image = try container.decode(String.self, forKey: CodingKeys.image)
                let duration = try container.decode(Int.self, forKey: CodingKeys.duration)
                self = .video(text: text, image: image, duration: duration)
            case "voice":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                let duration = try container.decode(Int.self, forKey: CodingKeys.duration)
                self = .voice(text: text, duration: duration)
            case "file":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                self = .file(text)
            case "report":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                let reason = try container.decode(ReportReason.self, forKey: CodingKeys.reason)
                self = .report(text: text, reason: reason)
            case "chat":
                let text = try container.decode(String.self, forKey: CodingKeys.text)
                let chatLink = try container.decode(MsgChatLink.self, forKey: CodingKeys.chatLink)
                let ownerSig = try container.decodeIfPresent(LinkOwnerSig.self, forKey: CodingKeys.ownerSig)
                self = .chat(text: text, chatLink: chatLink, ownerSig: ownerSig)
            default:
                let text = try? container.decode(String.self, forKey: CodingKeys.text)
                self = .unknown(type: type, text: text ?? "unknown message format")
            }
        } catch {
            self = .unknown(type: "unknown", text: "invalid message format")
        }
    }
}

extension MsgContent: Encodable {
    public func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        switch self {
        case let .text(text):
            try container.encode("text", forKey: .type)
            try container.encode(text, forKey: .text)
        case let .link(text, preview):
            try container.encode("link", forKey: .type)
            try container.encode(text, forKey: .text)
            try container.encode(preview, forKey: .preview)
        case let .image(text, image):
            try container.encode("image", forKey: .type)
            try container.encode(text, forKey: .text)
            try container.encode(image, forKey: .image)
        case let .video(text, image, duration):
            try container.encode("video", forKey: .type)
            try container.encode(text, forKey: .text)
            try container.encode(image, forKey: .image)
            try container.encode(duration, forKey: .duration)
        case let .voice(text, duration):
            try container.encode("voice", forKey: .type)
            try container.encode(text, forKey: .text)
            try container.encode(duration, forKey: .duration)
        case let .file(text):
            try container.encode("file", forKey: .type)
            try container.encode(text, forKey: .text)
        case let .report(text, reason):
            try container.encode("report", forKey: .type)
            try container.encode(text, forKey: .text)
            try container.encode(reason, forKey: .reason)
        case let .chat(text, chatLink, ownerSig):
            try container.encode("chat", forKey: .type)
            try container.encode(text, forKey: .text)
            try container.encode(chatLink, forKey: .chatLink)
            try container.encodeIfPresent(ownerSig, forKey: .ownerSig)
        // TODO use original JSON and type
        case let .unknown(_, text):
            try container.encode("text", forKey: .type)
            try container.encode(text, forKey: .text)
        }
    }
}

public enum MsgContentTag: Codable, Hashable {
    case text
    case link
    case image
    case video
    case voice
    case file
    case report
    case chat
    case unknown(type: String)

    public var rawValue: String {
        switch self {
        case .text: return "text"
        case .link: return "link"
        case .image: return "image"
        case .video: return "video"
        case .voice: return "voice"
        case .file: return "file"
        case .report: return "report"
        case .chat: return "chat"
        case let .unknown(type): return type
        }
    }

    public init(from decoder: Decoder) throws {
        let s = try decoder.singleValueContainer().decode(String.self)
        switch s {
        case "text": self = .text
        case "link": self = .link
        case "image": self = .image
        case "video": self = .video
        case "voice": self = .voice
        case "file": self = .file
        case "report": self = .report
        case "chat": self = .chat
        case "liveText": self = .text
        default: self = .unknown(type: s)
        }
    }

    public func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        try container.encode(rawValue)
    }
}

public enum MsgChatLink: Equatable, Hashable {
    case contact(connLink: String, profile: Profile, business: Bool)
    case invitation(invLink: String, profile: Profile)
    case group(connLink: String, groupProfile: GroupProfile)

    public var isPublicGroup: Bool {
        if case let .group(_, gp) = self { gp.publicGroup != nil } else { false }
    }

    public var connLinkStr: String {
        switch self {
        case let .group(connLink, _): connLink
        case let .contact(connLink, _, _): connLink
        case let .invitation(invLink, _): invLink
        }
    }

    public var image: String? {
        switch self {
        case let .group(_, groupProfile): groupProfile.image
        case let .contact(_, profile, _): profile.image
        case let .invitation(_, profile): profile.image
        }
    }

    public var displayName: String {
        switch self {
        case let .group(_, groupProfile): groupProfile.displayName
        case let .contact(_, profile, _): profile.displayName
        case let .invitation(_, profile): profile.displayName
        }
    }

    public var icon: Image {
        switch self {
        case let .group(_, groupProfile):
            Image(systemName: groupProfile.isChannel ? "antenna.radiowaves.left.and.right.circle.fill" : "person.2.circle.fill")
        case let .contact(_, profile, business):
            business ? Image(systemName: "briefcase.circle.fill") : peerTypeIcon(profile.peerType)
        case let .invitation(_, profile):
            peerTypeIcon(profile.peerType)
        }
    }

    public func smallIcon(agent: Image = Image("agent")) -> Image {
        switch self {
        case let .group(_, groupProfile):
            Image(systemName: groupProfile.isChannel ? "antenna.radiowaves.left.and.right" : "person.2")
        case let .contact(_, profile, business):
            business ? Image(systemName: "briefcase") : peerTypeIcon(profile.peerType, person: Image(systemName: "person"), agent: agent)
        case let .invitation(_, profile):
            peerTypeIcon(profile.peerType, person: Image(systemName: "person"), agent: agent)
        }
    }

    public var fullName: String {
        switch self {
        case let .group(_, groupProfile): groupProfile.fullName
        case let .contact(_, profile, _): profile.fullName
        case let .invitation(_, profile): profile.fullName
        }
    }

    public var shortDescription: String? {
        let s: String? = switch self {
        case let .group(_, groupProfile): groupProfile.shortDescr
        case let .contact(_, profile, _): profile.shortDescr
        case let .invitation(_, profile): profile.shortDescr
        }
        if let d = s?.trimmingCharacters(in: .whitespacesAndNewlines), !d.isEmpty { return d }
        return nil
    }

    public func infoLine(signed: Bool) -> String {
        var s: String = switch self {
        case let .group(_, groupProfile):
            groupProfile.isChannel
                ? NSLocalizedString("Channel link", comment: "chat link info line")
                : NSLocalizedString("Group link", comment: "chat link info line")
        case let .contact(_, _, business):
            business
                ? NSLocalizedString("Business address", comment: "chat link info line")
                : NSLocalizedString("Contact address", comment: "chat link info line")
        case .invitation:
            NSLocalizedString("One-time link", comment: "chat link info line")
        }
        if signed {
            s += " " + NSLocalizedString("(from owner)", comment: "chat link info line")
        }
        return s
    }
}

extension MsgChatLink: Decodable {
    private enum CodingKeys: String, CodingKey {
        case type, connLink, invLink, profile, business, groupProfile
    }

    public init(from decoder: Decoder) throws {
        let container = try decoder.container(keyedBy: CodingKeys.self)
        let type = try container.decode(String.self, forKey: .type)
        switch type {
        case "contact":
            let connLink = try container.decode(String.self, forKey: .connLink)
            let profile = try container.decode(Profile.self, forKey: .profile)
            let business = try container.decode(Bool.self, forKey: .business)
            self = .contact(connLink: connLink, profile: profile, business: business)
        case "invitation":
            let invLink = try container.decode(String.self, forKey: .invLink)
            let profile = try container.decode(Profile.self, forKey: .profile)
            self = .invitation(invLink: invLink, profile: profile)
        case "group":
            let connLink = try container.decode(String.self, forKey: .connLink)
            let groupProfile = try container.decode(GroupProfile.self, forKey: .groupProfile)
            self = .group(connLink: connLink, groupProfile: groupProfile)
        default:
            throw DecodingError.dataCorruptedError(forKey: .type, in: container, debugDescription: "Unknown MsgChatLink type: \(type)")
        }
    }
}

extension MsgChatLink: Encodable {
    public func encode(to encoder: Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        switch self {
        case let .contact(connLink, profile, business):
            try container.encode("contact", forKey: .type)
            try container.encode(connLink, forKey: .connLink)
            try container.encode(profile, forKey: .profile)
            try container.encode(business, forKey: .business)
        case let .invitation(invLink, profile):
            try container.encode("invitation", forKey: .type)
            try container.encode(invLink, forKey: .invLink)
            try container.encode(profile, forKey: .profile)
        case let .group(connLink, groupProfile):
            try container.encode("group", forKey: .type)
            try container.encode(connLink, forKey: .connLink)
            try container.encode(groupProfile, forKey: .groupProfile)
        }
    }
}

public struct LinkOwnerSig: Codable, Equatable, Hashable {
    public var ownerId: String?
    public var chatBinding: String
    public var ownerSig: String
}

public struct FormattedText: Decodable, Hashable {
    public var text: String
    public var format: Format?

    public init(text: String, format: Format? = nil) {
        self.text = text
        self.format = format
    }

    public static func plain(_ text: String) -> [FormattedText] {
        text.isEmpty
        ? []
        : [FormattedText(text: text, format: nil)]
    }

    public var isSecret: Bool {
        if case .secret = format { true } else { false }
    }

    public var linkUri: String? {
        switch format {
        case .uri: text
        case let .hyperLink(_, linkUri): isEmailLink ? nil : linkUri
        default: nil
        }
    }

    public var isEmailLink: Bool {
        if case let .hyperLink(_, linkUri) = format { linkUri.hasPrefix("mailto:") } else { false }
    }
}

public enum BlockToken: Decodable, Hashable {
    case lineBreak
    case softBreak
    case hardBreak
    case paragraphBreak(lineBreaks: Int)
    case indent
    case headingMark(level: Int)
    case headingClose
    case headingUnderline(level: Int)
    case listMark(number: String?)
    case quoteMark
    case fenceMark(language: String?)
    case rowMark
    case cellMark
    case delimiterRow(columns: [TableAlign])
    case ruleMark

    public var drawnText: String {
        switch self {
        case .softBreak: " "
        case .lineBreak, .hardBreak: "\n"
        case let .paragraphBreak(lineBreaks): String(repeating: "\n", count: lineBreaks)
        default: ""
        }
    }

    public var previewText: String {
        switch self {
        case .softBreak, .hardBreak, .cellMark: " "
        case .lineBreak, .paragraphBreak: "\n"
        case let .listMark(number): (number ?? "•") + " "
        default: ""
        }
    }
}

public enum MarkdownBlock: Decodable, Hashable {
    case paragraph(content: SegmentRange)
    case heading(level: Int, content: SegmentRange)
    case codeBlock(language: String?, content: SegmentRange)
    case quote(content: SegmentRange)
    case list(items: [ListEntry])
    case table(columns: [TableAlign], header: [SegmentRange], rows: [[SegmentRange]])
    case rule(mark: SegmentRange)

    public var isHeading: Bool {
        if case .heading = self { true } else { false }
    }

    public var isCard: Bool {
        switch self {
        case .codeBlock, .table, .rule: true
        case .paragraph, .heading, .quote, .list: false
        }
    }
}

public struct ListEntry: Decodable, Hashable {
    public var number: String?
    public var content: SegmentRange
    public var items: [ListEntry]
}

public struct SegmentRange: Decodable, Hashable {
    public var from: Int
    public var to: Int
}

public enum TableAlign: String, Decodable, Hashable {
    case none
    case left
    case center
    case right
}

public struct BlockTextRange {
    public var range: SegmentRange
    public var inRow: Bool
}

extension MarkdownBlock {
    public var textRanges: [BlockTextRange] {
        switch self {
        case let .paragraph(content), let .heading(_, content), let .codeBlock(_, content), let .quote(content):
            [BlockTextRange(range: content, inRow: false)]
        case let .list(items):
            listEntries(items, 0).map { BlockTextRange(range: $0.entry.content, inRow: false) }
        case let .table(_, header, rows):
            ([header] + rows).flatMap { row in row.enumerated().map { c, cell in BlockTextRange(range: cell, inRow: c > 0) } }
        case .rule:
            []
        }
    }
}

public func listEntries(_ items: [ListEntry], _ level: Int) -> [(entry: ListEntry, level: Int)] {
    items.flatMap { [(entry: $0, level: level)] + listEntries($0.items, level + 1) }
}

public func blockTextRanges(_ blocks: [MarkdownBlock]) -> [BlockTextRange] {
    blocks.flatMap { $0.textRanges }
}

public struct FoldLimits {
    public var maxLines: Int
    public var shownLines: Int
    public var lineChars: Int

    public init(maxLines: Int, shownLines: Int, lineChars: Int) {
        self.maxLines = maxLines
        self.shownLines = shownLines
        self.lineChars = lineChars
    }
}

public struct ShownText {
    public var formattedText: [FormattedText]
    public var markdownBlocks: [MarkdownBlock]?

    public init(formattedText: [FormattedText], markdownBlocks: [MarkdownBlock]?) {
        self.formattedText = formattedText
        self.markdownBlocks = markdownBlocks
    }
}

public func foldLimits(_ meta: CIMeta) -> FoldLimits {
    meta.silent
    ? FoldLimits(maxLines: 8, shownLines: 4, lineChars: 32)
    : FoldLimits(maxLines: 24, shownLines: 16, lineChars: 32)
}

private struct TextCut {
    var position: Int
    var mark: Bool
    var lineStart: Int
    var lineEnd: Int
}

public func foldedText(_ text: ShownText, _ limits: FoldLimits, _ drawnText: (FormattedText) -> String) -> ShownText? {
    let fts = text.formattedText
    let unwrapped = (text.markdownBlocks ?? []).compactMap(unwrappedSegments)
    var drawn: [UInt16] = []
    var starts: [Int] = []
    var ends: [Int] = []
    var used = 0
    var lineStart = 0
    var lineSegment = -1
    var cut: TextCut? = nil
    func lineEnds(_ segment: Int) -> Bool {
        let lineSeg = lineSegment < 0 ? segment : lineSegment
        let end = drawn.count
        let c = unwrapped.contains { $0.contains(lineSeg) } ? 1 : max(1, (end - lineStart + limits.lineChars - 1) / limits.lineChars)
        if cut == nil && used + c >= limits.shownLines {
            cut = cutIn(drawn, lineStart, end, used, c, limits)
        }
        used += c
        return used > limits.maxLines
    }
    for (i, ft) in fts.enumerated() {
        let s = Array(drawnText(ft).utf16)
        starts.append(drawn.count)
        ends.append(drawn.count + s.count)
        for ch in s {
            if lineSegment < 0 { lineSegment = i }
            if ch == 10 {
                if lineEnds(i), let cut {
                    return keptText(text, drawn, starts, ends, cut)
                }
                lineStart = drawn.count + 1
                lineSegment = -1
            }
            drawn.append(ch)
        }
    }
    if lineEnds(fts.count), let cut {
        return keptText(text, drawn, starts, ends, cut)
    }
    return nil
}

private func unwrappedSegments(_ block: MarkdownBlock) -> Range<Int>? {
    switch block {
    case let .codeBlock(_, content):
        return content.from..<max(content.from, content.to)
    case let .table(_, header, rows):
        guard let first = header.first ?? rows.first?.first, let last = rows.last?.last ?? header.last else { return nil }
        return first.from..<max(first.from, last.to)
    default:
        return nil
    }
}

private func cutIn(_ drawn: [UInt16], _ start: Int, _ end: Int, _ used: Int, _ c: Int, _ limits: FoldLimits) -> TextCut {
    if used + c == limits.shownLines {
        return TextCut(position: end, mark: false, lineStart: start, lineEnd: end)
    }
    let q = start + (limits.shownLines - used) * limits.lineChars
    let p = stride(from: q, to: q - limits.lineChars, by: -1).first { $0 < end && drawn[$0] == 32 } ?? q
    return TextCut(position: p > 0 && UTF16.isLeadSurrogate(drawn[p - 1]) ? p - 1 : p, mark: true, lineStart: start, lineEnd: end)
}

private func keptText(_ text: ShownText, _ drawn: [UInt16], _ starts: [Int], _ ends: [Int], _ cut: TextCut) -> ShownText {
    let fts = text.formattedText
    func segmentAt(_ p: Int) -> (Int, Int) {
        let i = starts.indices.first { starts[$0] <= p && p < ends[$0] } ?? starts.count
        guard i < fts.count else { return (i, 0) }
        switch fts[i].format {
        case nil, .bold, .italic, .strikeThrough, .snippet, .secret, .small, .colored: return (i, p - starts[i])
        default: return (i, 0)
        }
    }
    var mark = cut.mark
    var (i, o) = segmentAt(cut.position)
    func lineHasText() -> Bool {
        let keptEnd = i < starts.count ? starts[i] + o : drawn.count
        let from = segmentAt(cut.lineStart).0
        return (from..<max(from, min(i + 1, starts.count))).contains { j in
            if case .markup = fts[j].format { return false }
            return min(ends[j], keptEnd) > max(starts[j], cut.lineStart)
        }
    }
    if mark && !lineHasText() {
        if cut.lineStart == 0 {
            mark = i < ends.count && cut.lineEnd > ends[i]
            i += 1
            o = 0
        } else {
            mark = false
            (i, o) = segmentAt(cut.lineStart - 1)
        }
    }
    var kept = Array(fts[0..<min(i, fts.count)])
    if o > 0 {
        kept.append(FormattedText(text: String(decoding: fts[i].text.utf16.prefix(o), as: UTF16.self), format: fts[i].format))
    }
    let n = kept.count
    if mark {
        kept.append(FormattedText(text: "…"))
    }
    return ShownText(formattedText: kept, markdownBlocks: text.markdownBlocks?.compactMap { cutBlock($0, n, mark) })
}

private func cutRange(_ r: SegmentRange, _ n: Int, _ mark: Bool) -> SegmentRange? {
    if r.from >= n { return nil }
    return mark && r.to >= n ? SegmentRange(from: r.from, to: n + 1) : SegmentRange(from: r.from, to: min(r.to, n))
}

private func cutEntries(_ entries: [ListEntry], _ n: Int, _ mark: Bool) -> [ListEntry] {
    entries.compactMap { e in
        cutRange(e.content, n, mark).map { ListEntry(number: e.number, content: $0, items: cutEntries(e.items, n, mark)) }
    }
}

private func cutBlock(_ block: MarkdownBlock, _ n: Int, _ mark: Bool) -> MarkdownBlock? {
    switch block {
    case let .paragraph(content): return cutRange(content, n, mark).map { .paragraph(content: $0) }
    case let .heading(level, content): return cutRange(content, n, mark).map { .heading(level: level, content: $0) }
    case let .codeBlock(language, content): return cutRange(content, n, mark).map { .codeBlock(language: language, content: $0) }
    case let .quote(content): return cutRange(content, n, mark).map { .quote(content: $0) }
    case let .list(items):
        let entries = cutEntries(items, n, mark)
        return entries.isEmpty ? nil : .list(items: entries)
    case let .table(columns, header, rows):
        let cells = header.compactMap { cutRange($0, n, mark) }
        return cells.isEmpty ? nil : .table(columns: columns, header: cells, rows: rows.map { $0.compactMap { cutRange($0, n, mark) } }.filter { !$0.isEmpty })
    case let .rule(m): return m.from < n ? block : nil
    }
}

public func withReadMore(_ fold: ShownText, _ readMore: String) -> ShownText {
    let link = FormattedText(text: readMore, format: .modal(modalName: Format.modalMessage, text: ""))
    if let blocks = fold.markdownBlocks {
        let fts = fold.formattedText + [FormattedText(text: "\n", format: .markup(token: .lineBreak)), link]
        return ShownText(formattedText: fts, markdownBlocks: blocks + [.paragraph(content: SegmentRange(from: fts.count - 1, to: fts.count))])
    }
    return ShownText(formattedText: fold.formattedText + [FormattedText(text: "\n"), link], markdownBlocks: nil)
}

public func endsWithReadMore(_ fts: [FormattedText]?) -> Bool {
    if case .modal(Format.modalMessage, _)? = fts?.last?.format { true } else { false }
}

public func readMoreTypingIndex(_ fts: [FormattedText], _ blocks: [MarkdownBlock]) -> Int? {
    endsWithReadMore(fts) && blocks.count > 1 && !blocks[blocks.count - 2].isCard ? blockTextRanges(blocks).count - 2 : nil
}

public func headingSegments(_ size: Int, _ blocks: [MarkdownBlock]) -> [Bool] {
    var bold = [Bool](repeating: false, count: size)
    for case let .heading(_, content) in blocks {
        let from = min(max(content.from, 0), size)
        for i in from..<max(from, min(content.to, size)) { bold[i] = true }
    }
    return bold
}

public enum Format: Decodable, Equatable, Hashable {
    case bold(singleStar: Bool)
    case italic
    case strikeThrough
    case snippet
    case secret
    case small
    case colored(color: FormatColor)
    case uri
    case hyperLink(showText: String?, linkUri: String)
    case simplexLink(showText: String?, linkType: SimplexLinkType, simplexUri: String, smpHosts: [String])
    case simplexName(nameInfo: SimplexNameInfo)
    case chainAddressLink(showText: String?, chainAddress: ChainAddress, shortAddress: String, amount: String?, walletUri: String)
    case command(commandStr: String)
    case mention(memberName: String)
    case modal(modalName: String, text: String)
    case email
    case phone
    case escape
    case markup(token: BlockToken)
    case unknown

    // client-only format that opens a modal when tapped, see openMarkdownModal
    public static let modalDescription = "description"
    public static let modalMessage = "message"

    public var isSimplexLink: Bool {
        get {
            switch (self) {
            case .simplexLink: return true
            default: return false
            }
        }
    }
}

public enum ChainAddress: Decodable, Hashable {
    case symbol(symbol: String)
    case ticker(ticker: String, chainName: String?)
    case unknownChain(chainId: Int64)
    case unknownToken(tokenChain: TokenChain)

    public func linkText(_ showText: String?, shortAddress: String, amount: String?, messageSigned: Bool) -> ChainLinkText {
        let notSigned = messageSigned ? [] : [NSLocalizedString("not signed", comment: "chain address link")]
        func link(_ sign: String?, _ text: String, chainName: String? = nil, reason: String? = nil) -> ChainLinkText {
            let reasons = [reason].compactMap { $0 } + notSigned
            return ChainLinkText(label: showText, sign: sign, text: text, chainName: chainName, warning: reasons.isEmpty ? nil : reasons.joined(separator: ", "), toAddress: amount == nil ? nil : shortAddress)
        }
        switch self {
        case let .symbol(symbol): return link(symbol, amount ?? shortAddress)
        case let .ticker(ticker, chainName): return link(nil, "\(ticker)\u{00A0}\(amount ?? shortAddress)", chainName: chainName)
        case let .unknownChain(chainId): return link(nil, amount ?? shortAddress, chainName: chainIdName(chainId))
        case let .unknownToken(tokenChain): return link(nil, shortAddress, chainName: tokenChain.name, reason: NSLocalizedString("unknown token", comment: "chain address link"))
        }
    }
}

public enum TokenChain: Decodable, Hashable {
    case listed(chainName: String?)
    case unlisted(chainId: Int64)

    var name: String? {
        switch self {
        case let .listed(chainName): chainName
        case let .unlisted(chainId): chainIdName(chainId)
        }
    }
}

private func chainIdName(_ chainId: Int64) -> String {
    String.localizedStringWithFormat(NSLocalizedString("chain %@", comment: "chain address link"), String(chainId))
}

public struct ChainLinkText {
    public var label: String?
    public var sign: String?
    public var text: String
    public var chainName: String?
    public var warning: String?
    public var toAddress: String?

    public var signs: [String] {
        [warning == nil ? nil : "⚠\u{FE0E}", sign].compactMap { $0 }
    }

    public var shown: String {
        [label, (signs + [text]).joined(separator: "\u{00A0}"), chainName.map { "(\($0))" }, warning.map { "(\($0))" }].compactMap { $0 }.joined(separator: " ")
    }
}

public enum SimplexLinkType: String, Decodable, Hashable {
    case contact
    case invitation
    case group
    case channel
    case relay

    public var description: String {
        switch self {
        case .contact: return NSLocalizedString("SimpleX contact address", comment: "simplex link type")
        case .invitation: return NSLocalizedString("SimpleX one-time invitation", comment: "simplex link type")
        case .group: return NSLocalizedString("SimpleX group link", comment: "simplex link type")
        case .channel: return NSLocalizedString("SimpleX channel link", comment: "simplex link type")
        case .relay: return NSLocalizedString("SimpleX relay address", comment: "simplex link type")
        }
    }
}

public struct SimplexNameInfo: Codable, Equatable, Hashable {
    public var nameType: SimplexNameType
    public var nameDomain: SimplexDomain

    // mirrors backend shortNameInfoStr: "#name" for a simplex public group, else prefix + full domain
    public var shortStr: String {
        if nameType == .publicGroup && nameDomain.nameTLD == .simplex && nameDomain.subDomain.isEmpty {
            return "#" + nameDomain.domain
        } else {
            return (nameType == .publicGroup ? "#" : "@") + nameDomain.fullDomainName
        }
    }

    public init(nameType: SimplexNameType, nameDomain: SimplexDomain) {
        self.nameType = nameType
        self.nameDomain = nameDomain
    }
}

public struct SimplexDomain: Codable, Equatable, Hashable {
    public var nameTLD: SimplexTLD
    public var domain: String
    public var subDomain: [String]

    // mirrors backend fullDomainName: reverse(subDomain) ++ [domain] ++ tld
    public var fullDomainName: String {
        let tld: [String]
        switch nameTLD {
        case .simplex: tld = ["simplex"]
        case .testing: tld = ["testing"]
        case .web: tld = []
        }
        return (subDomain.reversed() + [domain] + tld).joined(separator: ".")
    }

    public var cmdString: String {
        "domain=\(fullDomainName)"
    }

    public init(nameTLD: SimplexTLD, domain: String, subDomain: [String]) {
        self.nameTLD = nameTLD
        self.domain = domain
        self.subDomain = subDomain
    }
}

public enum SimplexTLD: String, Codable, Hashable {
    case simplex
    case testing
    case web
}

public enum SimplexNameType: String, Codable, Hashable {
    case publicGroup
    case contact
}

public struct SimplexDomainProof: Codable, Hashable {
    public var linkOwnerId: String?
    public var presHeader: String
    public var signature: String
}

public enum FormatColor: String, Decodable, Hashable {
    case red = "red"
    case green = "green"
    case blue = "blue"
    case yellow = "yellow"
    case cyan = "cyan"
    case magenta = "magenta"
    case black = "black"
    case white = "white"

    public var uiColor: Color? {
        switch (self) {
        case .red: .red
        case .green: .green
        case .blue: .blue
        case .yellow: .yellow
        case .cyan: .cyan
        case .magenta: .purple
        case .black: nil
        case .white: nil
        }
    }
}

public enum ReportReason: Hashable {
    case spam
    case content
    case community
    case profile
    case other
    case unknown(type: String)

    public static var supportedReasons: [ReportReason] = [.spam, .content, .community, .profile, .other]

    public var text: String {
        switch self {
        case .spam: return NSLocalizedString("Spam", comment: "report reason")
        case .content: return NSLocalizedString("Inappropriate content", comment: "report reason")
        case .community: return NSLocalizedString("Community guidelines violation", comment: "report reason")
        case .profile: return NSLocalizedString("Inappropriate profile", comment: "report reason")
        case .other: return NSLocalizedString("Another reason", comment: "report reason")
        case let .unknown(type): return type
        }
    }

    public var attrString: NSAttributedString {
        let descr = UIFontDescriptor.preferredFontDescriptor(withTextStyle: .body)
        return NSAttributedString(string: text.isEmpty ? self.text : "\(self.text): ", attributes: [
            .font: UIFont(descriptor: descr.withSymbolicTraits(.traitItalic) ?? descr, size: 0),
            .foregroundColor: UIColor(Color.red)
        ])
    }
}

extension ReportReason: Encodable {
    public func encode(to encoder: Encoder) throws {
        var container = encoder.singleValueContainer()
        switch self {
        case .spam: try container.encode("spam")
        case .content: try container.encode("content")
        case .community: try container.encode("community")
        case .profile: try container.encode("profile")
        case .other: try container.encode("other")
        case let .unknown(type): try container.encode(type)
        }
    }
}

extension ReportReason: Decodable {
    public init(from decoder: Decoder) throws {
        let container = try decoder.singleValueContainer()
        let type = try container.decode(String.self)
        switch type {
        case "spam": self = .spam
        case "content", "illegal": self = .content
        case "community": self = .community
        case "profile": self = .profile
        case "other": self = .other
        default: self = .unknown(type: type)
        }
    }
}

// Struct to use with simplex API
public struct LinkPreview: Codable, Equatable, Hashable {
    public init(uri: String, title: String, description: String = "", image: String) {
        self.uri = uri
        self.title = title
        self.description = description
        self.image = image
    }

    public var uri: String
    public var title: String
    // TODO remove once optional in haskell
    public var description: String = ""
    public var image: String
}

public enum NtfTknStatus: String, Decodable, Hashable {
    case new = "NEW"
    case registered = "REGISTERED"
    case invalid = "INVALID"
    case invalidBad = "INVALID,BAD"
    case invalidTopic = "INVALID,TOPIC"
    case invalidExpired = "INVALID,EXPIRED"
    case invalidUnregistered = "INVALID,UNREGISTERED"
    case confirmed = "CONFIRMED"
    case active = "ACTIVE"
    case expired = "EXPIRED"

    public var workingToken: Bool {
        switch self {
        case .new: true
        case .registered: true
        case .invalid: false
        case .invalidBad: false
        case .invalidTopic: false
        case .invalidExpired: false
        case .invalidUnregistered: false
        case .confirmed: true
        case .active: true
        case .expired: false
        }
    }

    public var text: String {
        switch self {
        case .new: NSLocalizedString("New", comment: "token status text")
        case .registered: NSLocalizedString("Registered", comment: "token status text")
        case .invalid: NSLocalizedString("Invalid", comment: "token status text")
        case .invalidBad: NSLocalizedString("Invalid (bad token)", comment: "token status text")
        case .invalidTopic: NSLocalizedString("Invalid (wrong topic)", comment: "token status text")
        case .invalidExpired: NSLocalizedString("Invalid (expired)", comment: "token status text")
        case .invalidUnregistered: NSLocalizedString("Invalid (unregistered)", comment: "token status text")
        case .confirmed: NSLocalizedString("Confirmed", comment: "token status text")
        case .active: NSLocalizedString("Active", comment: "token status text")
        case .expired: NSLocalizedString("Expired", comment: "token status text")
        }
    }

    public func info(register: Bool) -> String {
        switch self {
        case .new: return NSLocalizedString("Please wait for token to be registered.", comment: "token info")
        case .registered: fallthrough
        case .confirmed: return NSLocalizedString("Please wait for token activation to complete.", comment: "token info")
        case .active: return NSLocalizedString("You should receive notifications.", comment: "token info")
        case .invalid: fallthrough
        case .invalidBad: fallthrough
        case .invalidTopic: fallthrough
        case .invalidExpired: fallthrough
        case .invalidUnregistered: fallthrough
        case .expired:
            return register
            ? NSLocalizedString("Register notification token?", comment: "token info")
            : NSLocalizedString("Please try to disable and re-enable notfications.", comment: "token info")
        }
    }
}

public struct SndFileTransfer: Decodable, Hashable {

}

public struct RcvFileTransfer: Decodable, Hashable {
    public let fileId: Int64
}

public struct FileTransferMeta: Decodable, Hashable {
    public let fileId: Int64
    public let fileName: String
    public let filePath: String
    public let fileSize: Int64
}

public enum CICallStatus: String, Decodable, Hashable {
    case pending
    case missed
    case rejected
    case accepted
    case negotiated
    case progress
    case ended
    case error

    func text(_ sec: Int) -> String {
        switch self {
        case .pending: return NSLocalizedString("calling…", comment: "call status")
        case .missed: return NSLocalizedString("missed call", comment: "call status")
        case .rejected: return NSLocalizedString("rejected call", comment: "call status")
        case .accepted: return NSLocalizedString("accepted call", comment: "call status")
        case .negotiated: return NSLocalizedString("connecting call", comment: "call status")
        case .progress: return NSLocalizedString("call in progress", comment: "call status")
        case .ended: return String.localizedStringWithFormat(NSLocalizedString("ended call %@", comment: "call status"), durationText(sec))
        case .error: return NSLocalizedString("call error", comment: "call status")
        }
    }
}

public func durationText(_ sec: Int) -> String {
    let s = sec % 60
    let m = sec / 60
    return m < 60
        ? String(format: "%02d:%02d", m, s)
        : String(format: "%02d:%02d:%02d", m / 60, m % 60, s)
}

public enum MsgErrorType: Decodable, Hashable {
    case msgSkipped(fromMsgId: Int64, toMsgId: Int64)
    case msgBadId(msgId: Int64)
    case msgBadHash
    case msgDuplicate

    var text: String {
        switch self {
        case let .msgSkipped(fromMsgId, toMsgId):
            return String.localizedStringWithFormat(NSLocalizedString("%d skipped message(s)", comment: "integrity error chat item"), toMsgId - fromMsgId + 1)
        case .msgBadHash: return NSLocalizedString("bad message hash", comment: "integrity error chat item") // not used now
        case .msgBadId: return NSLocalizedString("bad message ID", comment: "integrity error chat item") // not used now
        case .msgDuplicate: return NSLocalizedString("duplicate message", comment: "integrity error chat item") // not used now
        }
    }
}

public enum RcvMsgError: Decodable, Hashable {
    case dropped(attempts: Int)
    case parseError(parseError: String)

    var text: String {
        switch self {
        case let .dropped(attempts):
            String.localizedStringWithFormat(NSLocalizedString("removed (%d attempts)", comment: "receive error chat item"), attempts)
        case let .parseError(parseError):
            String.localizedStringWithFormat(NSLocalizedString("error: %@", comment: "receive error chat item"), parseError)
        }
    }
}

public struct CIGroupInvitation: Decodable, Hashable {
    public var groupId: Int64
    public var groupMemberId: Int64
    public var localDisplayName: GroupName
    public var groupProfile: GroupProfile
    public var status: CIGroupInvitationStatus

    var text: String {
        String.localizedStringWithFormat(NSLocalizedString("invitation to group %@", comment: "group name"), groupProfile.displayName)
    }

    public static func getSample(groupId: Int64 = 1, groupMemberId: Int64 = 1, localDisplayName: GroupName = "team", groupProfile: GroupProfile = GroupProfile.sampleData, status: CIGroupInvitationStatus = .pending) -> CIGroupInvitation {
        CIGroupInvitation(groupId: groupId, groupMemberId: groupMemberId, localDisplayName: localDisplayName, groupProfile: groupProfile, status: status)
    }
}

public enum CIGroupInvitationStatus: String, Decodable, Hashable {
    case pending
    case accepted
    case rejected
    case expired
}

public struct E2EEInfo: Decodable, Hashable {
    public var pqEnabled: Bool?
    public var `public`: Bool?
}

public enum RcvDirectEvent: Decodable, Hashable {
    case contactDeleted
    case profileUpdated(fromProfile: Profile, toProfile: Profile)
    case groupInvLinkReceived(groupProfile: Profile)

    var text: String {
        switch self {
        case .contactDeleted: return NSLocalizedString("deleted contact", comment: "rcv direct event chat item")
        case let .profileUpdated(fromProfile, toProfile): return profileUpdatedText(fromProfile, toProfile)
        case let .groupInvLinkReceived(groupProfile):
            return String.localizedStringWithFormat(NSLocalizedString("requested connection from group %@", comment: "rcv direct event chat item"), groupProfile.displayName)
        }
    }

    private func profileUpdatedText(_ from: Profile, _ to: Profile) -> String {
        if to.displayName != from.displayName || to.fullName != from.fullName {
            String.localizedStringWithFormat(NSLocalizedString("contact %@ changed to %@", comment: "profile update event chat item"), from.profileViewName, to.profileViewName)
        } else if to.image != from.image {
            to.image == nil
            ? NSLocalizedString("removed profile picture", comment: "profile update event chat item")
            : NSLocalizedString("set new profile picture", comment: "profile update event chat item")
        } else if to.contactLink != from.contactLink {
            to.contactLink == nil
            ? NSLocalizedString("removed contact address", comment: "profile update event chat item")
            : NSLocalizedString("set new contact address", comment: "profile update event chat item")
        } else {
            // shouldn't happen if backend correctly creates item; UI should be synchronized with backend
            NSLocalizedString("updated profile", comment: "profile update event chat item")
        }
    }
}

public enum RcvGroupEvent: Decodable, Hashable {
    case memberAdded(groupMemberId: Int64, profile: Profile)
    case memberConnected
    case memberAccepted(groupMemberId: Int64, profile: Profile)
    case userAccepted
    case memberLeft
    case memberRole(groupMemberId: Int64, profile: Profile, role: GroupMemberRole)
    case memberBlocked(groupMemberId: Int64, profile: Profile, blocked: Bool)
    case userRole(role: GroupMemberRole)
    case memberDeleted(groupMemberId: Int64, profile: Profile)
    case userDeleted
    case groupDeleted
    case groupUpdated(groupProfile: GroupProfile)
    case invitedViaGroupLink
    case memberCreatedContact
    case memberProfileUpdated(fromProfile: Profile, toProfile: Profile)
    case newMemberPendingReview
    case msgBadSignature

    var text: String { text(isChannel: false) }

    func text(isChannel: Bool) -> String {
        switch self {
        case let .memberAdded(_, profile):
            return String.localizedStringWithFormat(NSLocalizedString("invited %@", comment: "rcv group event chat item"), profile.profileViewName)
        case .memberConnected: return NSLocalizedString("member connected", comment: "rcv group event chat item")
        case let .memberAccepted(_, profile):
            return String.localizedStringWithFormat(NSLocalizedString("accepted %@", comment: "rcv group event chat item"), profile.profileViewName)
        case .userAccepted: return NSLocalizedString("accepted you", comment: "rcv group event chat item")
        case .memberLeft: return NSLocalizedString("left", comment: "rcv group event chat item")
        case let .memberRole(_, profile, role):
            return  String.localizedStringWithFormat(NSLocalizedString("changed role of %@ to %@", comment: "rcv group event chat item"), profile.profileViewName, role.text(isChannel: isChannel))
        case let .memberBlocked(_, profile, blocked):
            if blocked {
                return String.localizedStringWithFormat(NSLocalizedString("blocked %@", comment: "rcv group event chat item"), profile.profileViewName)
            } else {
                return String.localizedStringWithFormat(NSLocalizedString("unblocked %@", comment: "rcv group event chat item"), profile.profileViewName)
            }
        case let .userRole(role):
            return String.localizedStringWithFormat(NSLocalizedString("changed your role to %@", comment: "rcv group event chat item"), role.text(isChannel: isChannel))
        case let .memberDeleted(_, profile):
            return String.localizedStringWithFormat(NSLocalizedString("removed %@", comment: "rcv group event chat item"), profile.profileViewName)
        case .userDeleted: return NSLocalizedString("removed you", comment: "rcv group event chat item")
        case .groupDeleted: return isChannel
            ? NSLocalizedString("deleted channel", comment: "rcv group event chat item")
            : NSLocalizedString("deleted group", comment: "rcv group event chat item")
        case .groupUpdated: return isChannel
            ? NSLocalizedString("updated channel profile", comment: "rcv group event chat item")
            : NSLocalizedString("updated group profile", comment: "rcv group event chat item")
        case .invitedViaGroupLink: return NSLocalizedString("invited via your group link", comment: "rcv group event chat item")
        case .memberCreatedContact: return NSLocalizedString("requested connection", comment: "rcv group event chat item")
        case let .memberProfileUpdated(fromProfile, toProfile): return profileUpdatedText(fromProfile, toProfile)
        case .newMemberPendingReview: return NSLocalizedString("New member wants to join the group.", comment: "rcv group event chat item")
        case .msgBadSignature: return NSLocalizedString("message rejected: bad signature", comment: "rcv group event chat item")
        }
    }

    private func profileUpdatedText(_ from: Profile, _ to: Profile) -> String {
        if to.displayName != from.displayName || to.fullName != from.fullName {
            String.localizedStringWithFormat(NSLocalizedString("member %@ changed to %@", comment: "profile update event chat item"), from.profileViewName, to.profileViewName)
        } else if to.image != from.image {
            to.image == nil
            ? NSLocalizedString("removed profile picture", comment: "profile update event chat item")
            : NSLocalizedString("set new profile picture", comment: "profile update event chat item")
        } else {
            // shouldn't happen if backend correctly creates item; UI should be synchronized with backend
            NSLocalizedString("updated profile", comment: "profile update event chat item")
        }
    }
}

public enum SndGroupEvent: Decodable, Hashable {
    case memberRole(groupMemberId: Int64, profile: Profile, role: GroupMemberRole)
    case userRole(role: GroupMemberRole)
    case memberBlocked(groupMemberId: Int64, profile: Profile, blocked: Bool)
    case memberDeleted(groupMemberId: Int64, profile: Profile)
    case userLeft
    case groupUpdated(groupProfile: GroupProfile)
    case memberAccepted(groupMemberId: Int64, profile: Profile)
    case userPendingReview

    var text: String { text(isChannel: false) }

    func text(isChannel: Bool) -> String {
        switch self {
        case let .memberRole(_, profile, role):
            return  String.localizedStringWithFormat(NSLocalizedString("you changed role of %@ to %@", comment: "snd group event chat item"), profile.profileViewName, role.text(isChannel: isChannel))
        case let .userRole(role):
            return String.localizedStringWithFormat(NSLocalizedString("you changed role for yourself to %@", comment: "snd group event chat item"), role.text(isChannel: isChannel))
        case let .memberBlocked(_, profile, blocked):
            if blocked {
                return String.localizedStringWithFormat(NSLocalizedString("you blocked %@", comment: "snd group event chat item"), profile.profileViewName)
            } else {
                return String.localizedStringWithFormat(NSLocalizedString("you unblocked %@", comment: "snd group event chat item"), profile.profileViewName)
            }
        case let .memberDeleted(_, profile):
            return String.localizedStringWithFormat(NSLocalizedString("you removed %@", comment: "snd group event chat item"), profile.profileViewName)
        case .userLeft: return NSLocalizedString("you left", comment: "snd group event chat item")
        case .groupUpdated: return isChannel
            ? NSLocalizedString("channel profile updated", comment: "snd group event chat item")
            : NSLocalizedString("group profile updated", comment: "snd group event chat item")
        case .memberAccepted: return NSLocalizedString("you accepted this member", comment: "snd group event chat item")
        case .userPendingReview:
            return NSLocalizedString("Please wait for group moderators to review your request to join the group.", comment: "snd group event chat item")
        }
    }
}

public enum RcvConnEvent: Decodable, Hashable {
    case switchQueue(phase: SwitchPhase)
    case ratchetSync(syncStatus: RatchetSyncState)
    case verificationCodeReset
    case pqEnabled(enabled: Bool)

    var text: String {
        switch self {
        case let .switchQueue(phase):
            if case .completed = phase {
                return NSLocalizedString("changed address for you", comment: "chat item text")
            }
            return NSLocalizedString("changing address…", comment: "chat item text")
        case let .ratchetSync(syncStatus):
            return ratchetSyncStatusToText(syncStatus)
        case .verificationCodeReset:
            return NSLocalizedString("security code changed", comment: "chat item text")
        case let .pqEnabled(enabled):
            if enabled {
                return NSLocalizedString("quantum resistant e2e encryption", comment: "chat item text")
            } else {
                return NSLocalizedString("standard end-to-end encryption", comment: "chat item text")
            }
        }
    }
}

func ratchetSyncStatusToText(_ ratchetSyncStatus: RatchetSyncState) -> String {
    switch ratchetSyncStatus {
    case .ok: return NSLocalizedString("encryption ok", comment: "chat item text")
    case .allowed: return NSLocalizedString("encryption re-negotiation allowed", comment: "chat item text")
    case .required: return NSLocalizedString("encryption re-negotiation required", comment: "chat item text")
    case .started: return NSLocalizedString("agreeing encryption…", comment: "chat item text")
    case .agreed: return NSLocalizedString("encryption agreed", comment: "chat item text")
    }
}

public enum SndConnEvent: Decodable, Hashable {
    case switchQueue(phase: SwitchPhase, member: GroupMemberRef?)
    case ratchetSync(syncStatus: RatchetSyncState, member: GroupMemberRef?)
    case pqEnabled(enabled: Bool)

    var text: String {
        switch self {
        case let .switchQueue(phase, member):
            if let name = member?.profile.profileViewName {
                return phase == .completed
                ? String.localizedStringWithFormat(NSLocalizedString("you changed address for %@", comment: "chat item text"), name)
                : String.localizedStringWithFormat(NSLocalizedString("changing address for %@…", comment: "chat item text"), name)
            }
            return phase == .completed
            ? NSLocalizedString("you changed address", comment: "chat item text")
            : NSLocalizedString("changing address…", comment: "chat item text")
        case let .ratchetSync(syncStatus, member):
            if let name = member?.profile.profileViewName {
                switch syncStatus {
                case .ok: return String.localizedStringWithFormat(NSLocalizedString("encryption ok for %@", comment: "chat item text"), name)
                case .allowed: return String.localizedStringWithFormat(NSLocalizedString("encryption re-negotiation allowed for %@", comment: "chat item text"), name)
                case .required: return String.localizedStringWithFormat(NSLocalizedString("encryption re-negotiation required for %@", comment: "chat item text"), name)
                case .started: return String.localizedStringWithFormat(NSLocalizedString("agreeing encryption for %@…", comment: "chat item text"), name)
                case .agreed: return String.localizedStringWithFormat(NSLocalizedString("encryption agreed for %@", comment: "chat item text"), name)
                }
            }
            return ratchetSyncStatusToText(syncStatus)
        case let .pqEnabled(enabled):
            if enabled {
                return NSLocalizedString("quantum resistant e2e encryption", comment: "chat item text")
            } else {
                return NSLocalizedString("standard end-to-end encryption", comment: "chat item text")
            }
        }
    }
}

public enum SwitchPhase: String, Decodable, Hashable {
    case started
    case confirmed
    case secured
    case completed
}

public enum ChatItemTTL: Identifiable, Comparable, Hashable {
    case day
    case week
    case month
    case year
    case seconds(_ seconds: Int64)
    case none

    public static var values: [ChatItemTTL] { [.none, .year, .month, .week, .day] }

    public var id: Self { self }

    public init(_ seconds: Int64) {
        switch seconds {
        case 0: self = .none
        case 86400: self = .day
        case 7 * 86400: self = .week
        case 30 * 86400: self = .month
        case 365 * 86400: self = .year
        default: self = .seconds(seconds)
        }
    }

    public var deleteAfterText: String {
        switch self {
        case .day: return NSLocalizedString("1 day", comment: "delete after time")
        case .week: return NSLocalizedString("1 week", comment: "delete after time")
        case .month: return NSLocalizedString("1 month", comment: "delete after time")
        case .year: return NSLocalizedString("1 year", comment: "delete after time")
        case let .seconds(seconds): return String.localizedStringWithFormat(NSLocalizedString("%d seconds(s)", comment: "delete after time"), seconds)
        case .none: return NSLocalizedString("never", comment: "delete after time")
        }
    }

    public var seconds: Int64 {
        switch self {
        case .day: return 86400
        case .week: return 7 * 86400
        case .month: return 30 * 86400
        case .year: return 365 * 86400
        case let .seconds(seconds): return seconds
        case .none: return 0
        }
    }

    private var comparisonValue: Int64 {
        if self.seconds == 0 {
            return Int64.max
        } else {
            return self.seconds
        }
    }

    public static func < (lhs: Self, rhs: Self) -> Bool {
        return lhs.comparisonValue < rhs.comparisonValue
    }
}

public enum ChatTTL: Identifiable, Hashable {
    case userDefault(ChatItemTTL)
    case chat(ChatItemTTL)

    public var id: Self { self }

    public var text: String {
        switch self {
        case let .chat(ttl): return ttl.deleteAfterText
        case let .userDefault(ttl): return String.localizedStringWithFormat(
            NSLocalizedString("default (%@)", comment: "delete after time"),
            ttl.deleteAfterText)
        }
    }

    public var neverExpires: Bool {
        switch self {
        case let .chat(ttl): return ttl.seconds == 0
        case let .userDefault(ttl): return ttl.seconds == 0
        }
    }

    public var value: Int64? {
        switch self {
        case let .chat(ttl): return ttl.seconds
        case .userDefault: return nil
        }
    }

    public var usingDefault: Bool {
        switch self {
        case .userDefault: return true
        case .chat: return false
        }
    }
}

public struct ChatTag: Decodable, Hashable {
    public var chatTagId: Int64
    public var chatTagText: String
    public var chatTagEmoji: String?

    public var id: Int64 { chatTagId }

    public init(chatTagId: Int64, chatTagText: String, chatTagEmoji: String?) {
        self.chatTagId = chatTagId
        self.chatTagText = chatTagText
        self.chatTagEmoji = chatTagEmoji
    }
}

public struct ChatItemInfo: Decodable, Hashable {
    public var itemVersions: [ChatItemVersion]
    public var memberDeliveryStatuses: [MemberDeliveryStatus]?
    public var forwardedFromChatItem: AChatItem?
    public var fileXftpServers: [String]?
}

public struct ChatItemVersion: Decodable, Hashable {
    public var chatItemVersionId: Int64
    public var msgContent: MsgContent
    public var formattedText: [FormattedText]?
    public var markdownBlocks: [MarkdownBlock]?
    public var itemVersionTs: Date
    public var createdAt: Date
}

public struct MemberDeliveryStatus: Decodable, Hashable {
    public var groupMemberId: Int64
    public var memberDeliveryStatus: GroupSndStatus
    public var sentViaProxy: Bool?
}
