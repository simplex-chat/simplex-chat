import Foundation
import SimpleXChat

enum NameOpens: Codable, Hashable {
    case address
    case channel(groupId: Int64)
    case channelDeleted
    case nothing

    var cmdString: String {
        switch self {
        case .address: "address"
        case let .channel(groupId): "channel=\(groupId)"
        case .channelDeleted, .nothing: "nothing"
        }
    }
}

struct NameCodeCheck: Decodable, Hashable {
    var codeShown: String
    var minLength: Int
    var years: Int
    var state: NameCodeState
}

struct NameTermsText: Decodable, Hashable {
    var community: Bool
    var link: String
    var termsHash: String
    var text: String
}

enum NameCodeOpens: Decodable, Hashable {
    case address
    case channel(groupId: Int64)
    case anotherAddress
    case anotherChannel
    case nothing
}

struct NameMoveCheck: Decodable, Hashable {
    var codeShown: String
    var simplexDomain: String
    var termEnds: Date
    var opens: NameCodeOpens
    var registrationId: String
    var terms: NameTermsText

    var movable: Bool {
        switch opens {
        case .address, .channel: true
        case .anotherAddress, .anotherChannel, .nothing: false
        }
    }
}

enum CheckedNameCode: Hashable {
    case prepaid(check: NameCodeCheck)
    case owner(check: NameMoveCheck)
}

enum NameMoveProgress: Decodable, Hashable {
    case released
    case moving
    case moved
}

enum NameAvailability: Decodable, Hashable {
    case available(price: Int64, years: Int)
    case registered
    case opensChat
    case reserved
    case tooShort(minLength: Int)
}

struct NameSearch: Decodable, Hashable {
    var simplexDomain: String
    var availability: NameAvailability
}

enum NameOrderKind: Decodable, Hashable {
    case code(codeShown: String, minLength: Int, years: Int)
    case paid(price: Int64, years: Int)
    case moved(codeShown: String)

    var orderYears: Int {
        switch self {
        case let .code(_, _, years): years
        case let .paid(_, years): years
        case .moved: 0
        }
    }

    var isMoved: Bool {
        if case .moved = self { true } else { false }
    }
}

func usdText(_ cents: Int64) -> String {
    "$\(cents / 100)." + String(format: "%02d", Int(cents % 100))
}

enum NotRegisteredReason: Decodable, Hashable {
    case failed(failReason: String)
    case closed(closedBy: String)
}

enum RegistrationStage: Decodable, Hashable {
    case ordering
    case waiting(registerAfter: Date)
    case registering
    case registered(expiresAt: Date, shownOn: NameShownOn)
    case signAgain(terms: NameTermsText)
    case taken
    case notRegistered(reason: NotRegisteredReason)
    case cancelled
}

enum NameShownOn: Decodable, Hashable {
    case this
    case another(simplexDomain: String)
    case notShown

    enum CodingKeys: String, CodingKey {
        case this
        case another
        case notShown = "none"
    }
}

enum NameOrderStage: Decodable, Hashable {
    case draft
    case browser(linkExpiresAt: Date)
    case sending
    case moving(progress: NameMoveProgress)
    case placed(registrationId: String, registration: RegistrationStage)
    case refused(reference: String?, refusal: String)
}

struct WalletAddress: Decodable, Hashable {
    var accountIndex: Int64
    var keyPath: String
    var address: String
}

struct WalletInfo: Decodable, Hashable {
    var accountIndexes: [Int64]
    var nextAccountIndex: Int64
    var wordsShown: Bool
}

struct NameOrder: Decodable, Hashable, Identifiable {
    var nameOrderId: Int64
    var simplexDomain: String
    var opens: NameOpens
    var account: WalletAddress
    var kind: NameOrderKind
    var stage: NameOrderStage
    var termEnds: Date
    var terms: NameTermsText
    var createdAt: Date

    var id: Int64 { nameOrderId }

    var registration: RegistrationStage? {
        if case let .placed(_, registration) = stage { registration } else { nil }
    }

    var active: Bool {
        switch stage {
        case .sending, .browser, .moving: return true
        case .placed:
            switch registration {
            case .ordering, .waiting, .registering, .signAgain: return true
            default: return false
            }
        default: return false
        }
    }

    var draft: Bool {
        if case .draft = stage { true } else { false }
    }

    var shownElsewhere: Bool {
        if case let .registered(_, shownOn) = registration, shownOn != .this { true } else { false }
    }

    var bought: Bool {
        switch stage {
        case .placed, .moving: true
        default: false
        }
    }
}

class NamesModel: ObservableObject {
    static let shared = NamesModel()
    @Published var userId: Int64? = nil
    @Published var orders: [NameOrder] = []
    @Published var wordsShown = false

    func set(userId: Int64, orders: [NameOrder], wordsShown: Bool) {
        self.userId = userId
        self.orders = orders
        self.wordsShown = wordsShown
        if orders.contains(where: { $0.bought }) { UserDefaults.standard.set(true, forKey: DEFAULT_SIMPLEX_NAME_BOUGHT) }
    }

    func update(userId: Int64, order: NameOrder) {
        guard self.userId == userId else { return }
        orders = (orders.filter { $0.nameOrderId != order.nameOrderId } + [order]).sorted { $0.nameOrderId > $1.nameOrderId }
        if order.bought { UserDefaults.standard.set(true, forKey: DEFAULT_SIMPLEX_NAME_BOUGHT) }
    }

    func remove(userId: Int64, nameOrderId: Int64) {
        guard self.userId == userId else { return }
        orders = orders.filter { $0.nameOrderId != nameOrderId }
    }

    func order(_ nameOrderId: Int64) -> NameOrder? {
        orders.first { $0.nameOrderId == nameOrderId }
    }

    var current: NameOrder? {
        orders.first { $0.active }
    }

    var ended: NameOrder? {
        if let order = orders.first(where: { !$0.draft }), !order.active { order } else { nil }
    }
}
