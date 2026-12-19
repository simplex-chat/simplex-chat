import SwiftUI
import SimpleXChat
import UniformTypeIdentifiers

private let nameTLD = ".simplex"

private let ownedByOther = "owned_by_other"

let namesTestBuild = false

func namesPaidInBrowser() -> Bool {
    namesTestBuild || !BadgeStore.shared.servedByAppStore || badgeBrowserAllowed
}

func namesPageUrl(_ browserOrder: String) -> String {
    "https://simplex.domains/#/pay?app=true&order=\(browserOrder)"
}

func namesEditUrl(_ registrationId: String) -> String {
    "https://simplex.domains/#/edit/\(registrationId)"
}

func copyWordsPrivately(_ words: [String]) {
    UIPasteboard.general.setItems(
        [[UTType.utf8PlainText.identifier: words.joined(separator: " ")]],
        options: [.localOnly: true, .expirationDate: Date().addingTimeInterval(60)]
    )
}

func localDate(_ date: Date) -> String {
    DateFormatter.localizedString(from: date, dateStyle: .medium, timeStyle: .none)
}

enum NamesScreen {
    case welcome(label: String)
    case search(code: String?, check: NameCodeCheck?, label: String = "")
    case selectAnother(taken: NameOrder)
    case setUpKey(next: () -> Void)
    case order(draft: NameOrderDraft)
    case registration(nameOrderId: Int64)
    case browserOrder(nameOrderId: Int64)
    case names
    case name(nameOrderId: Int64)
    case yourKey
    case saveKey
    case bringIn(code: String, check: NameMoveCheck)
    case setByHand
    case handSet(name: String, setByHand: (() -> Void)?)
}

final class NamesFlow: ObservableObject {
    @Published var stack: [NamesScreen]
    let target: NameOpens
    weak var sheet: UIViewController?

    init(_ root: NamesScreen, target: NameOpens) {
        stack = [root]
        self.target = target
    }

    func push(_ screen: NamesScreen) {
        stack.append(screen)
    }

    func back() {
        if stack.count > 1 { stack.removeLast() }
    }

    func replace(depth: Int, with screen: NamesScreen) {
        stack = Array(stack.prefix(depth)) + [screen]
    }

    func closeTo(depth: Int) {
        if depth == 0 { close() } else { stack = Array(stack.prefix(depth)) }
    }

    var orderDepth: Int {
        stack.lastIndex { if case .welcome = $0 { true } else { false } }
            ?? stack.lastIndex { if case .search(code: nil, check: _, label: _) = $0 { true } else { false } }
            ?? 0
    }

    func close() {
        sheet?.dismiss(animated: true)
    }
}

final class NameOrderDraft: ObservableObject {
    @Published var order: NameOrder
    @Published var accepted: Bool
    let changeOpens: (NameOpens) async throws -> NameOrder
    let place: (NameOrder) async throws -> NameOrder
    let onPlaced: (NameOrder) -> Void
    let remove: (() -> Void)?
    let keptPayment: Bool
    let target: NameOpens

    init(order: NameOrder, accepted: Bool, changeOpens: @escaping (NameOpens) async throws -> NameOrder, place: @escaping (NameOrder) async throws -> NameOrder, onPlaced: @escaping (NameOrder) -> Void, remove: (() -> Void)? = nil, keptPayment: Bool = false, target: NameOpens) {
        self.order = order
        self.accepted = accepted
        self.changeOpens = changeOpens
        self.place = place
        self.onPlaced = onPlaced
        self.remove = remove
        self.keptPayment = keptPayment
        self.target = target
    }
}

func getNameScreen(label: String = "") -> NamesScreen {
    UserDefaults.standard.bool(forKey: DEFAULT_SIMPLEX_NAME_BOUGHT) ? .search(code: nil, check: nil, label: label) : .welcome(label: label)
}

func showNames(_ user: User, _ root: NamesScreen, target: NameOpens = .address) {
    let flow = NamesFlow(root, target: target)
    flow.sheet = showAppSheet {
        NamesFlowView(user: user, flow: flow)
    }
}

func showChannelNames(_ user: User, groupId: Int64, claimedName: String?, setNameByHand: @escaping () -> Void) {
    if user.hidden { return setNameByHand() }
    Task {
        await loadNameOrders(user)
        await MainActor.run {
            let names = NamesModel.shared
            let order = names.orders.first { $0.opens == .channel(groupId: groupId) && !$0.draft && !$0.shownElsewhere }
            if let order, names.userId == user.userId {
                showNames(user, orderScreen(order), target: order.opens)
            } else if let claimedName {
                showNames(user, .handSet(name: claimedName, setByHand: setNameByHand), target: .channel(groupId: groupId))
            } else {
                showNames(user, getNameScreen(), target: .channel(groupId: groupId))
            }
        }
    }
}

private func orderTarget(_ opens: NameOpens) -> NameOpens {
    if case .channel = opens { opens } else { .address }
}

private func channelName(_ groupId: Int64) -> String {
    ChatModel.shared.getGroupChat(groupId)?.chatInfo.displayName ?? "\(groupId)"
}

private func opensText(_ profileName: String, _ opens: NameOpens) -> String {
    switch opens {
    case .address: String.localizedStringWithFormat(NSLocalizedString("%@'s address", comment: "name opens"), profileName)
    case let .channel(groupId): "#" + channelName(groupId)
    case .channelDeleted: NSLocalizedString("A deleted channel", comment: "name opens")
    case .nothing: NSLocalizedString("Nothing", comment: "name opens")
    }
}

func showSimplexNames(_ user: User) {
    if user.hidden { return showNames(user, .setByHand) }
    Task {
        await loadNameOrders(user)
        await MainActor.run {
            let names = NamesModel.shared
            showNames(user, names.userId == user.userId && names.orders.contains { !$0.draft } ? .names : getNameScreen())
        }
    }
}

func openNameOrderLink(_ user: User) {
    Task {
        await loadNameOrders(user)
        await MainActor.run {
            let names = NamesModel.shared
            if names.userId == user.userId, let order = names.current ?? names.ended {
                showNames(user, orderScreen(order), target: orderTarget(order.opens))
            }
        }
    }
}

func openNameCodeLink(_ user: User, _ code: String) {
    Task {
        do {
            let checked = try await apiCheckNameCode(user.userId, code)
            await MainActor.run {
                switch checked {
                case let .prepaid(check) where check.state != .unused:
                    showAlert(NSLocalizedString("Name not registered", comment: "alert title"), message: nameCodeStateText(check.state))
                case let .prepaid(check): showNames(user, .search(code: code, check: check))
                case let .owner(check): showNames(user, .bringIn(code: code, check: check))
                }
            }
        } catch let error {
            await MainActor.run { showNameErrorAlert(error) }
        }
    }
}

func loadNameOrders(_ user: User) async {
    do {
        let r = try await apiGetNameOrders(user.userId)
        await MainActor.run { NamesModel.shared.set(userId: user.userId, orders: r.nameOrders, wordsShown: r.wordsShown) }
    } catch let error {
        logger.error("apiGetNameOrders: \(responseError(error))")
    }
}

private func orderScreen(_ order: NameOrder) -> NamesScreen {
    if case .registered = order.registration { return .name(nameOrderId: order.nameOrderId) }
    if case .browser = order.stage { return .browserOrder(nameOrderId: order.nameOrderId) }
    return .registration(nameOrderId: order.nameOrderId)
}

private func placedOrRefused(_ order: NameOrder) -> Bool {
    switch order.stage {
    case .placed, .refused: true
    default: false
    }
}

private func payInBrowser(_ userId: Int64, _ order: NameOrder) async throws -> NameOrder {
    let r = try await apiPayNameInBrowser(userId, order.nameOrderId, order.terms.termsHash)
    await MainActor.run { UIApplication.shared.open(URL(string: namesPageUrl(r.browserOrder))!) }
    return r.nameOrder
}

func showNameErrorAlert(_ error: Error) {
    showAlert(NSLocalizedString("Name not registered", comment: "alert title"), message: nameErrorText(error))
}

private func withRecoveryKey(_ user: User, _ flow: NamesFlow, next: @escaping () async -> Void) async {
    do {
        if try await apiGetWallet(user.userId) == nil {
            await MainActor.run {
                flow.push(.setUpKey(next: {
                    flow.back()
                    Task { await next() }
                }))
            }
        } else {
            await next()
        }
    } catch let error {
        await MainActor.run { showNameErrorAlert(error) }
    }
}

struct NamesFlowView: View {
    @EnvironmentObject var theme: AppTheme
    var user: User
    @ObservedObject var flow: NamesFlow
    @ObservedObject private var names = NamesModel.shared

    var body: some View {
        NavigationView {
            screen(flow.stack.last ?? .welcome(label: ""))
                .modifier(ThemedBackground())
                .navigationBarTitleDisplayMode(.inline)
                .toolbar {
                    ToolbarItem(placement: .navigationBarLeading) {
                        if flow.stack.count > 1 {
                            Button { flow.back() } label: { Image(systemName: "chevron.left") }
                        } else {
                            Button("Cancel") { flow.close() }
                        }
                    }
                }
        }
        .environmentObject(names)
    }

    @ViewBuilder private func screen(_ s: NamesScreen) -> some View {
        switch s {
        case let .welcome(label): NamesWelcomeLayout(onContinue: { flow.push(.search(code: nil, check: nil, label: label)) })
        case let .search(code, check, label):
            NameSearchView(
                user: user,
                code: code,
                check: check,
                opens: flow.target,
                initialLabel: label,
                canPay: namesPaidInBrowser(),
                onUseCode: code == nil ? useCode : nil,
                onYourNames: { flow.push(.names) },
                onUseName: useName,
                onRegister: { name in startOrder(code: code, name: name) }
            )
        case let .selectAnother(taken): selectAnother(taken)
        case let .setUpKey(next): RecoveryKeyView(created: false, onContinue: next)
        case let .order(draft):
            if let o = names.order(draft.order.nameOrderId), placedOrRefused(o) {
                registration(o.nameOrderId)
            } else {
                NameOrderView(user: user, draft: draft)
            }
        case let .registration(nameOrderId): registration(nameOrderId)
        case let .browserOrder(nameOrderId):
            if let order = names.order(nameOrderId), case .browser = order.stage {
                NameOrderView(user: user, draft: browserDraft(order))
            } else {
                registration(nameOrderId)
            }
        case .names: SimplexNamesView(user: user, openOrder: { flow.push(orderScreen($0)) }, register: { flow.push(getNameScreen()) }, showKey: { flow.push(.yourKey) })
        case let .name(nameOrderId): OwnSimplexNameView(user: user, nameOrderId: nameOrderId, showKey: { flow.push(.yourKey) })
        case .yourKey: YourRecoveryKeyView()
        case .saveKey: RecoveryKeyView(created: true, onContinue: flow.back)
        case let .bringIn(code, check): BringInNameView(user: user, code: code, check: check, flow: flow, onMoved: { placed($0, depth: flow.orderDepth) })
        case .setByHand: setByHand()
        case let .handSet(name, setNameByHand):
            HandSetNameLayout(
                profileName: user.displayName,
                name: name,
                opens: flow.target,
                copy: { UIPasteboard.general.string = name },
                moveIn: { flow.push(getNameScreen()) },
                setByHand: {
                    if let setNameByHand {
                        flow.close()
                        setNameByHand()
                    } else {
                        flow.push(.setByHand)
                    }
                }
            )
        }
    }

    private func registration(_ nameOrderId: Int64) -> some View {
        NameRegistrationView(user: user, nameOrderId: nameOrderId, close: flow.close, saveKey: { flow.push(.saveKey) }, searchAnother: { order in flow.push(.selectAnother(taken: order)) })
    }

    private func browserDraft(_ order: NameOrder) -> NameOrderDraft {
        let userId = user.userId
        let depth = max(0, flow.stack.count - 1)
        return NameOrderDraft(
            order: order,
            accepted: true,
            changeOpens: { _ in order },
            place: { o in try await payInBrowser(userId, o) },
            onPlaced: { inBrowser in NamesModel.shared.update(userId: userId, order: inBrowser) },
            remove: { removeBrowserOrder(order, depth: depth) },
            target: orderTarget(order.opens)
        )
    }

    private func removeBrowserOrder(_ order: NameOrder, depth: Int) {
        let userId = user.userId
        Task {
            do {
                try await apiDeleteNameOrder(userId, order.nameOrderId)
                await MainActor.run {
                    NamesModel.shared.remove(userId: userId, nameOrderId: order.nameOrderId)
                    flow.closeTo(depth: depth)
                }
            } catch let error {
                await MainActor.run { showNameErrorAlert(error) }
            }
        }
    }

    private func useCode(_ code: String, _ checked: CheckedNameCode) {
        switch checked {
        case let .prepaid(check): flow.push(.search(code: code, check: check))
        case let .owner(check): flow.push(.bringIn(code: code, check: check))
        }
    }

    private func useName(_ name: String) {
        let target = flow.target
        let depth = flow.orderDepth
        Task {
            do {
                switch target {
                case .address:
                    let u = try await apiSetUserDomain(name)
                    await MainActor.run { ChatModel.shared.updateUser(u) }
                case let .channel(groupId):
                    guard case let .group(groupInfo, _)? = ChatModel.shared.getGroupChat(groupId)?.chatInfo else { return }
                    var access = groupInfo.groupProfile.publicGroup?.publicGroupAccess ?? PublicGroupAccess()
                    access.groupDomainClaim = SimplexDomainClaim(domain: name)
                    let gInfo = try await apiSetPublicGroupAccess(groupId, access: access)
                    await MainActor.run { ChatModel.shared.updateGroup(gInfo) }
                case .channelDeleted, .nothing:
                    return
                }
                await loadNameOrders(user)
                await MainActor.run { flow.closeTo(depth: depth) }
            } catch {
                logger.error("useName: \(responseError(error))")
            }
        }
    }

    private func setByHand() -> some View {
        let simplexName = if let d = user.profile.contactDomain?.domain { "@\(d)" } else { "" }
        return SetSimplexDomainView(
            title: "Your SimpleX name",
            footer: "Let people connect to you via name registered with your SimpleX address.",
            prompt: "@yourname.simplex",
            simplexName: simplexName,
            broadcastWarning: NSLocalizedString("Profile update will be sent to your SimpleX contacts.", comment: "alert title"),
            save: { simplexDomain in
                do {
                    let u = try await apiSetUserDomain(simplexDomain)
                    await MainActor.run { ChatModel.shared.updateUser(u) }
                    return true
                } catch {
                    return false
                }
            }
        )
    }

    private func startOrder(code: String?, name: String) {
        let depth = flow.orderDepth
        Task {
            await withRecoveryKey(user, flow) {
                await draftOrder(code: code, name: name, depth: depth)
            }
        }
    }

    private func draftOrder(code: String?, name: String, depth: Int) async {
        do {
            let order: NameOrder
            do {
                order = try await apiCreateNameOrder(user.userId, name, flow.target, code)
            } catch let error {
                guard case .error(.nameOrderError(.noAddressLink)) = error as? ChatError else { throw error }
                await MainActor.run {
                    showAlert(NSLocalizedString("Opens", comment: "alert title"), message: NSLocalizedString("Your address has no short link, so the name opens nothing. To open your address, add a short link to it and order again.", comment: "alert message"))
                }
                order = try await apiCreateNameOrder(user.userId, name, .nothing, code)
            }
            let userId = user.userId
            let draft = NameOrderDraft(
                order: order,
                accepted: false,
                changeOpens: { opens in try await apiCreateNameOrder(userId, order.simplexDomain, opens, code) },
                place: { o in
                    if code != nil {
                        return try await apiRegisterNameWithCode(userId, o.nameOrderId, o.terms.termsHash)
                    }
                    return try await payInBrowser(userId, o)
                },
                onPlaced: { placed in
                    if code != nil {
                        self.placed(placed, depth: depth)
                    } else {
                        NamesModel.shared.update(userId: userId, order: placed)
                    }
                },
                remove: code == nil ? { removeBrowserOrder(order, depth: depth) } : nil,
                target: flow.target
            )
            await MainActor.run { flow.push(.order(draft: draft)) }
        } catch let error {
            await MainActor.run { showNameErrorAlert(error) }
        }
    }

    private func placed(_ order: NameOrder, depth: Int) {
        NamesModel.shared.update(userId: user.userId, order: order)
        flow.replace(depth: depth, with: .registration(nameOrderId: order.nameOrderId))
    }

    private func selectAnother(_ taken: NameOrder) -> some View {
        let check: NameCodeCheck? = if case let .code(codeShown, minLength, years) = taken.kind {
            NameCodeCheck(codeShown: codeShown, minLength: minLength, years: years, state: .unused)
        } else {
            nil
        }
        let kept: (price: Int64, years: Int)? = if case let .paid(price, years) = taken.kind { (price, years) } else { nil }
        return NameSearchView(user: user, code: check == nil ? nil : "", check: check, opens: taken.opens, kept: kept, onRegister: { name in selectName(taken, name) })
    }

    private func selectName(_ taken: NameOrder, _ name: String) {
        let depth = max(0, flow.stack.count - 2)
        let userId = user.userId
        Task {
            do {
                let terms = try await apiGetNameTerms(userId, name)
                var order = taken
                order.simplexDomain = name
                order.terms = terms
                order.stage = .draft
                let draft = NameOrderDraft(
                    order: order,
                    accepted: false,
                    changeOpens: { opens in
                        var o = order
                        o.opens = opens
                        return o
                    },
                    place: { o in try await apiSelectOrderName(userId, o.nameOrderId, o.simplexDomain, o.opens, o.terms.termsHash) },
                    onPlaced: { placed in self.placed(placed, depth: depth) },
                    keptPayment: { if case .paid = taken.kind { true } else { false } }(),
                    target: orderTarget(taken.opens)
                )
                await MainActor.run { flow.push(.order(draft: draft)) }
            } catch let error {
                await MainActor.run { showNameErrorAlert(error) }
            }
        }
    }
}

struct NamesStepLayout<Content: View>: View {
    @EnvironmentObject var theme: AppTheme
    var title: String
    var primary: (label: LocalizedStringKey, action: () -> Void)
    var primaryEnabled = true
    var textButtons: [(label: String, action: () -> Void)] = []
    var investorOffer = false
    @ViewBuilder var content: () -> Content

    var body: some View {
        GeometryReader { g in
            ScrollView {
                VStack(alignment: .center, spacing: 16) {
                    Text(title)
                        .font(.largeTitle)
                        .bold()
                        .foregroundColor(theme.colors.primary)
                        .multilineTextAlignment(.center)
                        .fixedSize(horizontal: false, vertical: true)
                    content()
                    Spacer(minLength: 0)
                    VStack(spacing: 10) {
                        Button(action: primary.action) { Text(primary.label) }
                            .buttonStyle(OnboardingButtonStyle(isDisabled: !primaryEnabled))
                            .disabled(!primaryEnabled)
                        ForEach(textButtons.indices, id: \.self) { i in
                            Button(action: textButtons[i].action) {
                                Text(textButtons[i].label).fontWeight(.medium).foregroundColor(theme.colors.primary)
                            }
                            .frame(height: 22)
                        }
                        if investorOffer { InvestorOffer(offer: "Invest in SimpleX Chat!") }
                    }
                }
                .padding(.horizontal, 25)
                .padding(.top, 8)
                .padding(.bottom, 20)
                .frame(minHeight: g.size.height)
            }
        }
    }
}

private struct NamesText: View {
    var text: String
    var color: Color? = nil

    var body: some View {
        Text(text)
            .foregroundColor(color)
            .multilineTextAlignment(.center)
            .fixedSize(horizontal: false, vertical: true)
            .frame(maxWidth: .infinity)
    }
}

private struct NamesTitle: View {
    @EnvironmentObject var theme: AppTheme
    var text: String

    var body: some View {
        Text(text)
            .font(.largeTitle)
            .bold()
            .foregroundColor(theme.colors.primary)
            .multilineTextAlignment(.center)
            .fixedSize(horizontal: false, vertical: true)
            .frame(maxWidth: .infinity)
            .padding(.horizontal)
            .padding(.top, 8)
            .padding(.bottom)
    }
}

private struct NameNote: View {
    var text: String
    var color: Color

    var body: some View {
        Text(text)
            .font(.callout)
            .frame(maxWidth: .infinity, alignment: .leading)
            .padding(14)
            .background(RoundedRectangle(cornerRadius: 10, style: .continuous).fill(color.opacity(0.12)))
            .padding(.horizontal)
            .padding(.vertical, 8)
    }
}

private struct NameRow: View {
    @EnvironmentObject var theme: AppTheme
    var title: String
    var value: String
    var valueColor: Color? = nil
    var checked = false
    var action: (icon: String, run: () -> Void)? = nil
    var link: (text: String, run: () -> Void)? = nil

    var body: some View {
        HStack {
            Text(title).foregroundColor(theme.colors.secondary)
            Spacer()
            Text(value).foregroundColor(valueColor)
            if checked {
                Image(systemName: "checkmark").foregroundColor(.green)
            }
            if let action {
                Button(action: action.run) { Image(systemName: action.icon).foregroundColor(theme.colors.primary) }
            }
            if let link {
                Button(action: link.run) { Text(link.text).foregroundColor(theme.colors.primary) }
            }
        }
        .padding(.vertical, 12)
    }
}

private struct NameRows<Content: View>: View {
    @ViewBuilder var content: () -> Content

    var body: some View {
        VStack(spacing: 0) {
            content()
        }
        .padding(.horizontal)
        .background(RoundedRectangle(cornerRadius: 12, style: .continuous).fill(Color(uiColor: .secondarySystemGroupedBackground)))
        .padding(.horizontal)
    }
}

struct NamesWelcomeLayout: View {
    @EnvironmentObject var theme: AppTheme
    var onContinue: () -> Void

    var body: some View {
        NamesStepLayout(
            title: NSLocalizedString("Your SimpleX name", comment: "names title"),
            primary: (label: "Continue", action: onContinue)
        ) {
            NamesText(text: NSLocalizedString("One name for your public channel and contact address.", comment: "names text"))
            NamesText(text: NSLocalizedString("People connect to you by @name.simplex.", comment: "names text"))
            Spacer(minLength: 0)
            ZStack {
                RoundedRectangle(cornerRadius: 10).fill(theme.colors.primary).frame(width: 56, height: 110)
                Text("@ name")
                    .font(.system(size: 18, weight: .bold))
                    .foregroundColor(theme.colors.primary)
                    .padding(.horizontal, 16)
                    .padding(.vertical, 6)
                    .background(Capsule().fill(theme.colors.background))
                    .overlay(Capsule().stroke(theme.colors.primary, lineWidth: 3))
            }
            .frame(width: 140, height: 120)
        }
    }
}

private func nameCodeComplete(_ text: String) -> Bool {
    text.filter { $0.isLetter || $0.isNumber }.count >= 23
}

private func nameCodeForm(_ text: String) -> Bool {
    text.hasPrefix("sn") && nameCodeComplete(text)
}

func searchName(_ userId: Int64, _ name: String, _ opens: NameOpens) async throws -> NameSearch {
    var search = try await apiSearchName(userId, name)
    if search.availability == .registered, await apiNameOpensChat(userId, name, opens) {
        search.availability = .opensChat
    }
    return search
}

private func nameLabel(_ text: String) -> String {
    String(text.lowercased().filter { ("a"..."z").contains($0) || ("0"..."9").contains($0) || $0 == "-" }.prefix(63))
}

struct NameSearchView: View {
    var user: User
    var code: String?
    var check: NameCodeCheck?
    var opens: NameOpens
    var kept: (price: Int64, years: Int)? = nil
    var initialLabel = ""
    var canPay = true
    var onUseCode: ((String, CheckedNameCode) -> Void)? = nil
    var onYourNames: (() -> Void)? = nil
    var onUseName: ((String) -> Void)? = nil
    var onRegister: (String) -> Void
    @ObservedObject private var names = NamesModel.shared
    @State private var label = ""
    @State private var search: NameSearch? = nil
    @State private var codeCheck: CheckedNameCode? = nil
    @State private var searchError: String? = nil
    @State private var searching = false

    var body: some View {
        let yourNames = onUseCode != nil && names.userId == user.userId && names.orders.contains { !$0.draft }
        NameSearchLayout(
            label: $label,
            code: code,
            check: check,
            search: search,
            codeCheck: codeCheck,
            searchError: searchError,
            searching: searching,
            kept: kept,
            canPay: canPay,
            onSearch: runSearch,
            onUseCode: { c in onUseCode?(label, c) },
            onYourNames: yourNames ? onYourNames : nil,
            investorOffer: canPay && onUseCode != nil,
            onUseName: onUseName,
            ownName: names.userId == user.userId && names.orders.contains { $0.simplexDomain == label + nameTLD },
            onRegister: onRegister
        )
        .onAppear {
            if label.isEmpty && !initialLabel.isEmpty {
                label = initialLabel
                runSearch()
            }
        }
        .onChange(of: label) { _ in
            search = nil
            codeCheck = nil
            searchError = nil
        }
    }

    private func runSearch() {
        let text = label
        let checksCode = onUseCode != nil && nameCodeForm(text)
        searching = true
        Task {
            var checked: Result<CheckedNameCode, Error>? = nil
            if checksCode {
                do {
                    checked = .success(try await apiCheckNameCode(user.userId, text))
                } catch let error {
                    checked = .failure(error)
                }
            }
            var found: Result<NameSearch, Error>? = nil
            if checked == nil || invalidCode(checked) {
                do {
                    found = .success(try await searchName(user.userId, text + nameTLD, opens))
                } catch let error {
                    found = .failure(error)
                }
            }
            await MainActor.run {
                searching = false
                guard label == text else { return }
                switch (found, checked) {
                case let (.success(s), _): search = s
                case let (.failure(error), _): searchError = nameErrorText(error)
                case let (nil, .success(c)): codeCheck = c
                case let (nil, .failure(error)): searchError = nameErrorText(error)
                case (nil, nil): break
                }
            }
        }
    }
}

private func invalidCode(_ r: Result<CheckedNameCode, Error>?) -> Bool {
    if case let .failure(error) = r, case .error(.nameOrderError(.invalidCode)) = error as? ChatError { true } else { false }
}

struct NameSearchLayout: View {
    @EnvironmentObject var theme: AppTheme
    @Binding var label: String
    var code: String? = nil
    var check: NameCodeCheck?
    var search: NameSearch?
    var codeCheck: CheckedNameCode? = nil
    var searchError: String?
    var searching: Bool
    var kept: (price: Int64, years: Int)? = nil
    var canPay = true
    var onSearch: () -> Void
    var onUseCode: (CheckedNameCode) -> Void = { _ in }
    var onYourNames: (() -> Void)? = nil
    var investorOffer = false
    var onUseName: ((String) -> Void)? = nil
    var ownName = false
    var onRegister: (String) -> Void

    var body: some View {
        let name = label + nameTLD
        let found: NameSearch? = if let search, search.simplexDomain == name { search } else { nil }
        let available = if let found, case let .available(price, _) = found.availability, kept == nil || price <= kept!.price, canPay || code != nil || kept != nil { true } else { false }
        let usableName: ((String) -> Void)? = if case .opensChat = found?.availability { onUseName } else { nil }
        let usableCode: CheckedNameCode? = if case let .prepaid(c) = codeCheck, c.state != .unused { nil } else { codeCheck }
        let searchable = found == nil && codeCheck == nil && label.count >= (check?.minLength ?? 1) && !searching
        let primary: (label: LocalizedStringKey, action: () -> Void) =
            if case .owner = codeCheck { ("Continue", { if let usableCode { onUseCode(usableCode) } }) }
            else if codeCheck != nil { ("Use this code", { if let usableCode { onUseCode(usableCode) } }) }
            else if found == nil { ("Search", onSearch) }
            else if let usableName { ("Use this name", { usableName(name) }) }
            else { (kept != nil ? "Register with your payment" : "Register", { onRegister(name) }) }
        NamesStepLayout(
            title: NSLocalizedString("Your SimpleX name", comment: "names title"),
            primary: primary,
            primaryEnabled: codeCheck != nil ? usableCode != nil : found == nil ? searchable : usableName != nil || available,
            investorOffer: investorOffer
        ) {
            HStack {
                TextField("name", text: Binding(get: { label }, set: { label = nameLabel($0) }))
                    .autocorrectionDisabled(true)
                    .textInputAutocapitalization(.never)
                    .submitLabel(.search)
                    .onSubmit { if searchable { onSearch() } }
                if codeCheck == nil { Text(nameTLD).foregroundColor(theme.colors.secondary) }
            }
            .padding(.horizontal, 12)
            .padding(.vertical, 14)
            .background(RoundedRectangle(cornerRadius: 10, style: .continuous).fill(theme.appColors.sentMessage))
            Group {
                if let check {
                    Text(String.localizedStringWithFormat(NSLocalizedString("Your code %@ covers names of %d or more characters.", comment: "names text"), check.codeShown, check.minLength))
                } else if let kept {
                    Text(String.localizedStringWithFormat(NSLocalizedString("Your payment is kept for another name, for %d years.", comment: "names text"), kept.years))
                } else {
                    Text("Enter name, code or key")
                }
            }
            .font(.caption)
            .foregroundColor(theme.colors.secondary)
            .frame(maxWidth: .infinity, alignment: .leading)
            if let onYourNames {
                Button(action: onYourNames) {
                    HStack {
                        Text("Your names").foregroundColor(theme.colors.onBackground)
                        Spacer()
                        Image(systemName: "chevron.right").foregroundColor(theme.colors.secondary)
                    }
                    .padding(.horizontal, 12)
                    .padding(.vertical, 12)
                    .background(RoundedRectangle(cornerRadius: 10, style: .continuous).fill(theme.appColors.sentMessage))
                }
            }
            switch codeCheck {
            case let .owner(c):
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("Name key of %@.", comment: "names text"), c.simplexDomain), color: .green)
            case let .prepaid(c) where c.state == .unused:
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("This code allows you to register a free name of %d or more characters, for %d years.", comment: "names text"), c.minLength, c.years), color: .green)
            case let .prepaid(c):
                NamesText(text: nameCodeStateText(c.state), color: .red)
            case nil:
                if let found {
                    NameSearchResult(search: found, codeYears: check?.years, kept: kept, ownName: ownName)
                    if case .available = found.availability, !canPay, code == nil, kept == nil {
                        NamesText(text: NSLocalizedString("Buying a name comes in a later version of the app. A code or a name key works now.", comment: "names text"), color: theme.colors.secondary)
                    }
                } else if let searchError {
                    Text(searchError).foregroundColor(.red)
                }
            }
        }
    }
}

private struct NameSearchResult: View {
    @EnvironmentObject var theme: AppTheme
    var search: NameSearch
    var codeYears: Int?
    var kept: (price: Int64, years: Int)?
    var ownName = false

    var body: some View {
        let (status, color): (String, Color) = switch search.availability {
        case .available: (NSLocalizedString("Available", comment: "name state"), .green)
        case .registered: (NSLocalizedString("Registered", comment: "name state"), .red)
        case .opensChat: (ownName ? NSLocalizedString("Your name · opens this chat", comment: "name state") : NSLocalizedString("Registered · opens this chat", comment: "name state"), .green)
        case .reserved: (NSLocalizedString("Reserved", comment: "name state"), .red)
        case let .tooShort(minLength): (String.localizedStringWithFormat(NSLocalizedString("Names have %d or more characters", comment: "name state"), minLength), .red)
        }
        HStack {
            VStack(alignment: .leading) {
                Text(search.simplexDomain).bold()
                Text(status).font(.caption).foregroundColor(color)
            }
            Spacer()
            if case let .available(price, years) = search.availability {
                VStack(alignment: .trailing) {
                    if let kept, price <= kept.price {
                        Text("Covered by your payment").font(.caption).foregroundColor(theme.colors.secondary)
                    } else if codeYears == nil {
                        Text(usdText(price)).bold()
                    }
                    if kept == nil {
                        Text(String.localizedStringWithFormat(NSLocalizedString("%d years", comment: "name years"), codeYears ?? years)).font(.caption).foregroundColor(theme.colors.secondary)
                    }
                }
            }
        }
        .padding(.horizontal, 12)
        .padding(.vertical, 10)
        .background(RoundedRectangle(cornerRadius: 10, style: .continuous).fill(theme.appColors.sentMessage))
    }
}

struct RecoveryKeyView: View {
    var created: Bool
    var onContinue: () -> Void
    @State private var keyCreated = false
    @State private var creating = false
    @State private var words: [String]? = nil

    var body: some View {
        if created || keyCreated {
            KeyCreatedLayout(words: $words, showWords: { withWords { words = $0 } }, copyWords: { withWords { copyWordsPrivately($0) } }, onContinue: onContinue)
        } else {
            SetUpKeyLayout(createKey: createKey)
        }
    }

    private func createKey() {
        if creating { return }
        creating = true
        Task {
            do {
                _ = try await apiCreateWallet()
                await MainActor.run {
                    creating = false
                    keyCreated = true
                }
            } catch let error {
                await MainActor.run {
                    creating = false
                    showNameErrorAlert(error)
                }
            }
        }
    }

    private func withWords(_ use: @escaping ([String]) -> Void) {
        func export() {
            Task {
                do {
                    let mnemonic = try await apiExportWalletMnemonic()
                    await MainActor.run {
                        use(mnemonic.split(separator: " ").map(String.init))
                        NamesModel.shared.wordsShown = true
                    }
                } catch let error {
                    await MainActor.run { showNameErrorAlert(error) }
                }
            }
        }
        if created {
            authenticate(reason: NSLocalizedString("Save your key", comment: "authentication reason")) { laResult in
                switch laResult {
                case .success, .unavailable: export()
                case .failed: break
                }
            }
        } else {
            export()
        }
    }
}

struct SetUpKeyLayout: View {
    @EnvironmentObject var theme: AppTheme
    var createKey: () -> Void

    var body: some View {
        NamesStepLayout(
            title: NSLocalizedString("Set up your recovery key", comment: "names title"),
            primary: (label: "Create a new key", action: createKey)
        ) {
            NamesText(text: NSLocalizedString("Your names are on a public blockchain, and a key on this device controls them. SimpleX does not hold this key.", comment: "names text"))
            Spacer(minLength: 0)
            Image(systemName: "key.fill")
                .resizable()
                .scaledToFit()
                .frame(width: 100, height: 100)
                .foregroundColor(theme.colors.primary)
        }
    }
}

struct KeyCreatedLayout: View {
    @EnvironmentObject var theme: AppTheme
    @Binding var words: [String]?
    var showWords: () -> Void
    var copyWords: () -> Void
    var onContinue: () -> Void

    var body: some View {
        NamesStepLayout(
            title: NSLocalizedString("Your key is created", comment: "names title"),
            primary: (label: "Continue", action: onContinue)
        ) {
            if let shown = words {
                NamesText(text: NSLocalizedString("Write the words down, in order, and keep them somewhere safe. Anyone who has them can take your names.", comment: "names text"))
                RecoveryWords(words: shown)
                Button { words = nil } label: { Text("Hide").foregroundColor(theme.colors.primary) }
            } else {
                NamesText(text: NSLocalizedString("It is on this device and controls your names. Save it now, or later from your name's screen.", comment: "names text"))
                HStack {
                    Text("•••••• •••••• ••••••").font(.system(.body, design: .monospaced))
                    Spacer()
                    Button(action: copyWords) { Image(systemName: "doc.on.doc").foregroundColor(theme.colors.primary) }
                }
                .padding(14)
                .background(RoundedRectangle(cornerRadius: 10, style: .continuous).fill(theme.appColors.sentMessage))
                Button(action: showWords) { Text("Show").foregroundColor(theme.colors.primary) }
            }
        }
    }
}

private struct RecoveryWords: View {
    @EnvironmentObject var theme: AppTheme
    var words: [String]

    var body: some View {
        VStack(alignment: .leading, spacing: 6) {
            HStack {
                Text(String.localizedStringWithFormat(NSLocalizedString("%d words", comment: "recovery key words"), words.count))
                    .font(.caption)
                    .foregroundColor(theme.colors.secondary)
                Spacer()
                Button { copyWordsPrivately(words) } label: {
                    Image(systemName: "doc.on.doc").foregroundColor(theme.colors.primary)
                }
            }
            ForEach(Array(stride(from: 0, to: words.count, by: 3)), id: \.self) { row in
                HStack {
                    ForEach(row..<min(row + 3, words.count), id: \.self) { i in
                        Text("\(i + 1) \(words[i])")
                            .font(.system(size: 13, design: .monospaced))
                            .frame(maxWidth: .infinity, alignment: .leading)
                    }
                }
            }
        }
        .padding(10)
        .background(RoundedRectangle(cornerRadius: 10, style: .continuous).fill(theme.appColors.sentMessage))
    }
}

private struct ConditionsCheckbox: View {
    @EnvironmentObject var theme: AppTheme
    var terms: NameTermsText
    @Binding var accepted: Bool
    var locked: Bool
    var showConditions: () -> Void

    var body: some View {
        HStack(spacing: 8) {
            Button { accepted.toggle() } label: {
                Image(systemName: accepted || locked ? "checkmark.square.fill" : "square")
                    .foregroundColor(accepted || locked ? theme.colors.primary : theme.colors.secondary)
            }
            .disabled(locked)
            Button(action: showConditions) {
                (Text("I accept the") + Text(verbatim: " ") + Text(terms.community ? "SimpleX Names Community Conditions" : "SimpleX Names Conditions of Use").foregroundColor(theme.colors.primary))
                    .font(.callout)
                    .foregroundColor(theme.colors.onBackground)
                    .multilineTextAlignment(.leading)
            }
            Spacer(minLength: 0)
        }
        .padding(.horizontal)
    }
}

private func showConditionsSheet(_ terms: NameTermsText, accept: @escaping () -> Void) {
    weak var sheet: UIViewController?
    sheet = showAppSheet(detents: [.medium(), .large()]) {
        NameConditionsView(terms: terms, openLink: { _ = UIApplication.shared.open(URL(string: terms.link)!) }, accept: {
            sheet?.dismiss(animated: true)
            accept()
        })
        .modifier(ThemedBackground())
    }
}

struct NameConditionsView: View {
    @EnvironmentObject var theme: AppTheme
    var terms: NameTermsText
    var openLink: () -> Void
    var accept: () -> Void

    var body: some View {
        VStack(spacing: 12) {
            Text(terms.community ? "SimpleX Names Community Conditions" : "SimpleX Names Conditions of Use")
                .font(.title2)
                .bold()
                .multilineTextAlignment(.center)
            ScrollView {
                Text((try? AttributedString(markdown: terms.text, options: AttributedString.MarkdownParsingOptions(interpretedSyntax: .inlineOnlyPreservingWhitespace))) ?? AttributedString(terms.text))
                    .frame(maxWidth: .infinity, alignment: .leading)
            }
            Button(action: openLink) { Text("Read the full conditions").foregroundColor(theme.colors.primary) }
            Button(action: accept) { Text("Accept") }
                .buttonStyle(OnboardingButtonStyle())
        }
        .padding(.horizontal)
        .padding(.vertical, 20)
    }
}

struct NameOrderView: View {
    var user: User
    @ObservedObject var draft: NameOrderDraft
    @State private var submitting = false

    var body: some View {
        NameOrderLayout(
            profileName: user.displayName,
            order: draft.order,
            accepted: $draft.accepted,
            submitting: submitting,
            setOpens: setOpens,
            showConditions: { showConditionsSheet(draft.order.terms) { draft.accepted = true } },
            register: register,
            remove: draft.remove,
            keptPayment: draft.keptPayment,
            target: draft.target
        )
    }

    private func setOpens(_ opens: NameOpens) {
        if submitting { return }
        submitting = true
        Task {
            do {
                let o = try await draft.changeOpens(opens)
                await MainActor.run {
                    submitting = false
                    if o.terms.termsHash != draft.order.terms.termsHash { draft.accepted = false }
                    draft.order = o
                }
            } catch let error {
                await MainActor.run {
                    submitting = false
                    showNameErrorAlert(error)
                }
            }
        }
    }

    private func register() {
        if submitting { return }
        submitting = true
        Task {
            do {
                let o = try await draft.place(draft.order)
                await MainActor.run {
                    submitting = false
                    draft.onPlaced(o)
                    draft.order = o
                }
            } catch let error {
                await MainActor.run {
                    submitting = false
                    showNameErrorAlert(error)
                }
            }
        }
    }
}

struct NameOrderLayout: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var order: NameOrder
    @Binding var accepted: Bool
    var submitting: Bool
    var setOpens: (NameOpens) -> Void
    var showConditions: () -> Void
    var register: () -> Void
    var remove: (() -> Void)? = nil
    var keptPayment = false
    var target: NameOpens = .address

    var body: some View {
        let waiting = if case .browser = order.stage { true } else { false }
        let fixedOpens = waiting || order.opens == .channelDeleted
        let openLink = if case .channel = target { NSLocalizedString("Open your channel", comment: "name row link") } else { NSLocalizedString("Open your address", comment: "name row link") }
        GeometryReader { g in
            ScrollView {
                VStack(spacing: 0) {
                    NamesTitle(text: NSLocalizedString("Check your order", comment: "names title"))
                    NameRows {
                        NameRow(title: NSLocalizedString("Name", comment: "name row"), value: order.simplexDomain)
                        Divider()
                        if fixedOpens {
                            NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: opensText(profileName, order.opens))
                        } else if order.opens != .nothing {
                            NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: opensText(profileName, order.opens), action: (icon: "xmark", run: { setOpens(.nothing) }))
                        } else {
                            NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: NSLocalizedString("Nothing", comment: "name opens"), link: (text: openLink, run: { setOpens(target) }))
                        }
                        Divider()
                        NameRow(title: NSLocalizedString("Until", comment: "name row"), value: String.localizedStringWithFormat(NSLocalizedString("%@ · %d years", comment: "name until"), localDate(order.termEnds), order.kind.orderYears))
                        Divider()
                        switch order.kind {
                        case let .code(codeShown, _, _): NameRow(title: NSLocalizedString("Code", comment: "name row"), value: codeShown)
                        case let .paid(price, _): NameRow(title: NSLocalizedString("Total", comment: "name row"), value: keptPayment ? NSLocalizedString("Covered by your payment", comment: "name row") : usdText(price))
                        case let .moved(codeShown): NameRow(title: NSLocalizedString("Name key", comment: "name row"), value: codeShown)
                        }
                    }
                    if case .code = order.kind {
                        Text("Free SimpleX name").foregroundColor(theme.colors.secondary).frame(maxWidth: .infinity, alignment: .leading).padding()
                    }
                    if waiting {
                        NameNote(text: String.localizedStringWithFormat(NSLocalizedString("Waiting for your payment. This goes on by itself once it's confirmed. %@ isn't held until then.", comment: "names note"), order.simplexDomain), color: theme.colors.primary)
                    }
                    Spacer(minLength: 0)
                    ConditionsCheckbox(terms: order.terms, accepted: $accepted, locked: waiting, showConditions: showConditions)
                    let label: LocalizedStringKey = if keptPayment { "Register with your payment" } else if case .paid = order.kind { "Pay in browser" } else { "Register with your code" }
                    let enabled = (accepted || waiting) && !submitting
                    Button(action: register) { Text(label) }
                        .buttonStyle(OnboardingButtonStyle(isDisabled: !enabled))
                        .disabled(!enabled)
                        .padding(.horizontal, 25)
                        .padding(.top, 10)
                    if waiting, let remove {
                        Button(action: remove) { Text("Remove order").fontWeight(.medium).foregroundColor(theme.colors.primary) }
                            .frame(height: 22)
                            .padding(.top, 10)
                    }
                }
                .padding(.bottom, 20)
                .frame(minHeight: g.size.height)
            }
        }
    }
}

struct BringInNameView: View {
    var user: User
    var code: String
    var check: NameMoveCheck
    var flow: NamesFlow
    var onMoved: (NameOrder) -> Void
    @Environment(\.scenePhase) private var scenePhase
    @State private var current: NameMoveCheck? = nil
    @State private var accepted = false
    @State private var moving = false
    @State private var checking = false
    @State private var leftWhileOff = false

    var body: some View {
        let check = current ?? self.check
        BringInNameLayout(
            profileName: user.displayName,
            check: check,
            accepted: $accepted,
            moving: moving,
            showConditions: { showConditionsSheet(check.terms) { accepted = true } },
            move: move,
            editLinks: { _ = UIApplication.shared.open(URL(string: namesEditUrl(check.registrationId))!) },
            checking: checking,
            checkAgain: checkAgain
        )
        .onChange(of: scenePhase) { phase in
            if phase == .background && !check.movable {
                leftWhileOff = true
            } else if phase == .active && leftWhileOff {
                leftWhileOff = false
                checkAgain()
            }
        }
    }

    private func checkAgain() {
        if checking { return }
        checking = true
        let userId = user.userId
        Task {
            do {
                if case let .owner(check) = try await apiCheckNameCode(userId, code) {
                    await MainActor.run { current = check }
                }
            } catch let error {
                await MainActor.run { showNameErrorAlert(error) }
            }
            await MainActor.run { checking = false }
        }
    }

    private func move() {
        if moving { return }
        moving = true
        let userId = user.userId
        let termsHash = (current ?? check).terms.termsHash
        Task {
            await withRecoveryKey(user, flow) {
                do {
                    let order = try await apiMoveName(userId, code, termsHash)
                    await MainActor.run { onMoved(order) }
                } catch let error {
                    await MainActor.run { showNameErrorAlert(error) }
                }
            }
            await MainActor.run { moving = false }
        }
    }
}

struct BringInNameLayout: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var check: NameMoveCheck
    @Binding var accepted: Bool
    var moving: Bool
    var showConditions: () -> Void
    var move: () -> Void
    var editLinks: () -> Void
    var checking = false
    var checkAgain: () -> Void = {}

    var body: some View {
        let moveOff = !check.movable
        GeometryReader { g in
            ScrollView {
                VStack(spacing: 0) {
                    NamesTitle(text: NSLocalizedString("Bring in a name", comment: "names title"))
                    NameRows {
                        NameRow(title: NSLocalizedString("Name key", comment: "name row"), value: check.codeShown, checked: true)
                        Divider()
                        NameRow(title: NSLocalizedString("Name", comment: "name row"), value: check.simplexDomain)
                        Divider()
                        NameRow(title: NSLocalizedString("Until", comment: "name row"), value: localDate(check.termEnds))
                        Divider()
                        switch check.opens {
                        case .address: NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: opensText(profileName, .address))
                        case let .channel(groupId): NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: opensText(profileName, .channel(groupId: groupId)))
                        case .anotherAddress: NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: NSLocalizedString("Another address", comment: "name opens"), valueColor: .red)
                        case .anotherChannel: NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: NSLocalizedString("Another channel", comment: "name opens"), valueColor: .red)
                        case .nothing: NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: NSLocalizedString("Nothing", comment: "name opens"), valueColor: .red)
                        }
                    }
                    Text("Moved into this app, it is controlled by your recovery key, and its name key can no longer be used for it.")
                        .foregroundColor(theme.colors.secondary)
                        .frame(maxWidth: .infinity, alignment: .leading)
                        .padding()
                    if moveOff {
                        NameNote(text: NSLocalizedString("Set your address or channel on the name at simplex.domains first. Saved links reach the app within a few minutes.", comment: "names note"), color: .red)
                    }
                    Spacer(minLength: 0)
                    if moveOff {
                        Button(action: checkAgain) { Text("Check again") }
                            .buttonStyle(OnboardingButtonStyle(isDisabled: checking))
                            .disabled(checking)
                            .padding(.horizontal, 25)
                            .padding(.top, 10)
                    } else {
                        ConditionsCheckbox(terms: check.terms, accepted: $accepted, locked: false, showConditions: showConditions)
                        let enabled = accepted && !moving
                        Button(action: move) { Text("Move into this app") }
                            .buttonStyle(OnboardingButtonStyle(isDisabled: !enabled))
                            .disabled(!enabled)
                            .padding(.horizontal, 25)
                            .padding(.top, 10)
                    }
                    if moveOff {
                        Button(action: editLinks) { Text("Edit links on simplex.domains").fontWeight(.medium).foregroundColor(theme.colors.primary) }
                            .frame(height: 22)
                            .padding(.top, 10)
                    }
                }
                .padding(.bottom, 20)
                .frame(minHeight: g.size.height)
            }
        }
    }
}

private enum StepState {
    case pending
    case running
    case done
    case failed
}

private struct StepsRow: View {
    @EnvironmentObject var theme: AppTheme
    var steps: [(label: String, state: StepState)]

    var body: some View {
        HStack(alignment: .top) {
            ForEach(steps.indices, id: \.self) { i in
                VStack(alignment: .leading, spacing: 4) {
                    stepIcon(i + 1, steps[i].state)
                    Text(steps[i].label)
                        .font(.caption)
                        .fontWeight(.medium)
                        .foregroundColor(steps[i].state == .running ? theme.colors.primary : theme.colors.onBackground)
                }
                .frame(maxWidth: .infinity, alignment: .leading)
            }
        }
        .padding()
    }

    @ViewBuilder private func stepIcon(_ number: Int, _ state: StepState) -> some View {
        switch state {
        case .done: Image(systemName: "checkmark.circle.fill").foregroundColor(.green).font(.system(size: 22))
        case .failed: Image(systemName: "xmark.circle.fill").foregroundColor(.red).font(.system(size: 22))
        case .pending, .running:
            let color = state == .running ? theme.colors.primary : theme.colors.secondary
            Text("\(number)")
                .font(.system(size: 12, weight: .medium))
                .foregroundColor(color)
                .frame(width: 22, height: 22)
                .overlay(Circle().stroke(color, lineWidth: 1.5))
        }
    }
}

private func registrationSteps(_ registration: RegistrationStage?) -> [(label: String, state: StepState)] {
    let ordering = NSLocalizedString("Ordering", comment: "name step")
    let ordered = NSLocalizedString("Ordered", comment: "name step")
    let waiting = NSLocalizedString("Waiting", comment: "name step")
    let registering = NSLocalizedString("Registering", comment: "name step")
    return switch registration {
    case nil, .ordering: [(ordering, .running), (waiting, .pending), (registering, .pending)]
    case .waiting, .signAgain: [(ordered, .done), (waiting, .running), (registering, .pending)]
    case .registering: [(ordered, .done), (waiting, .done), (registering, .running)]
    case .registered: [(ordered, .done), (waiting, .done), (NSLocalizedString("Registered", comment: "name step"), .done)]
    case .taken: [(ordered, .done), (waiting, .done), (NSLocalizedString("Taken", comment: "name step"), .failed)]
    case .notRegistered: [(ordered, .done), (waiting, .done), (NSLocalizedString("Not registered", comment: "name step"), .failed)]
    case .cancelled: [(ordered, .done), (waiting, .done), (NSLocalizedString("Cancelled", comment: "name step"), .failed)]
    }
}

private func moveSteps(_ progress: NameMoveProgress?) -> [(label: String, state: StepState)] {
    let released = NSLocalizedString("Released", comment: "name step")
    let shown = NSLocalizedString("Shown", comment: "name step")
    let moved = NSLocalizedString("Moved", comment: "name step")
    return switch progress {
    case .released, .moving: [(released, .done), (NSLocalizedString("Moving", comment: "name step"), .running), (shown, .pending)]
    case .moved: [(released, .done), (moved, .done), (shown, .running)]
    case nil: [(released, .done), (moved, .done), (shown, .done)]
    }
}

private func registeredNote(_ profileName: String, _ opens: NameOpens, _ wordsShown: Bool) -> String {
    let shown = switch opens {
    case .address: String.localizedStringWithFormat(NSLocalizedString("The name is shown on %@'s address now.", comment: "names note"), profileName)
    case let .channel(groupId): String.localizedStringWithFormat(NSLocalizedString("The name is shown on #%@ now.", comment: "names note"), channelName(groupId))
    case .channelDeleted, .nothing: NSLocalizedString("The name is yours. It opens nothing yet.", comment: "names note")
    }
    return wordsShown ? shown : shown + " " + NSLocalizedString("You can still save your recovery key.", comment: "names note")
}

struct NameRegistrationView: View {
    @EnvironmentObject var names: NamesModel
    var user: User
    var nameOrderId: Int64
    var close: () -> Void
    var saveKey: () -> Void
    var searchAnother: (NameOrder) -> Void
    @State private var now = Date.now

    var body: some View {
        if let order = names.order(nameOrderId) {
            NameRegistrationLayout(profileName: user.displayName, order: order, now: now, wordsShown: names.wordsShown, close: close, saveKey: saveKey, searchAnother: { searchAnother(order) }, acceptTerms: { terms in
                showConditionsSheet(terms) { sign(order, terms) }
            })
            .task(id: order.registration) {
                guard case let .waiting(registerAfter) = order.registration else { return }
                while !Task.isCancelled {
                    now = Date.now
                    if now >= registerAfter { break }
                    try? await Task.sleep(nanoseconds: 1_000_000000)
                }
            }
        }
    }

    private func sign(_ order: NameOrder, _ terms: NameTermsText) {
        Task {
            do {
                let o = try await apiSignNameOrder(user.userId, order.nameOrderId, terms.termsHash)
                await MainActor.run { names.update(userId: user.userId, order: o) }
            } catch let error {
                await MainActor.run { showNameErrorAlert(error) }
            }
        }
    }
}

struct NameRegistrationLayout: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var order: NameOrder
    var now: Date
    var wordsShown: Bool
    var close: () -> Void
    var saveKey: () -> Void
    var searchAnother: (() -> Void)?
    var acceptTerms: (NameTermsText) -> Void = { _ in }

    var body: some View {
        let name = order.simplexDomain
        let registration: RegistrationStage? = if case let .waiting(registerAfter) = order.registration, now >= registerAfter { .registering } else { order.registration }
        let kind = order.kind
        let paid = if case .paid = kind { true } else { false }
        let reference: String? = switch order.stage {
        case let .placed(registrationId, _):
            switch registration {
            case .registered: nil
            case .taken: paid ? registrationId : nil
            default: registrationId
            }
        case let .refused(reference, _): reference
        default: nil
        }
        GeometryReader { g in
            ScrollView {
                VStack(spacing: 0) {
                    header(name, registration, paid)
                    NameRows {
                        switch kind {
                        case let .code(codeShown, _, _):
                            NameRow(title: NSLocalizedString("Code", comment: "name row"), value: codeShown)
                            Divider()
                        case let .paid(price, _):
                            let paidState = switch registration {
                            case .waiting, .signAgain, .registering, .registered, .taken: true
                            default: false
                            }
                            NameRow(title: paidState ? NSLocalizedString("Paid", comment: "name row") : NSLocalizedString("Price", comment: "name row"), value: String.localizedStringWithFormat(NSLocalizedString("%@ · simplex.domains", comment: "name price"), usdText(price)))
                            Divider()
                        case .moved: EmptyView()
                        }
                        if case .moved = kind {
                            NameRow(title: NSLocalizedString("Until", comment: "name row"), value: localDate(order.termEnds))
                        } else if case .taken = registration {
                            NameRow(title: paid ? NSLocalizedString("Kept for", comment: "name row") : NSLocalizedString("Covers", comment: "name row"), value: String.localizedStringWithFormat(NSLocalizedString("One name, %d years", comment: "name row"), kind.orderYears))
                        } else if case .registered = registration {
                            EmptyView()
                        } else {
                            NameRow(title: NSLocalizedString("Until", comment: "name row"), value: String.localizedStringWithFormat(NSLocalizedString("%@ · %d years", comment: "name until"), localDate(order.termEnds), kind.orderYears))
                        }
                        if let reference {
                            Divider()
                            NameRow(title: NSLocalizedString("Order reference", comment: "name row"), value: reference, action: (icon: "doc.on.doc", run: {
                                UIPasteboard.general.string = String.localizedStringWithFormat(NSLocalizedString("Order reference: %@\nName address: %@", comment: "name support details"), reference, order.account.address)
                            }))
                        }
                    }
                    if reference != nil {
                        Text("Your name address is public. Send it with the order reference in any support requests.")
                            .font(.caption)
                            .foregroundColor(theme.colors.secondary)
                            .frame(maxWidth: .infinity, alignment: .leading)
                            .padding()
                    }
                    if case .code = kind, registration != .taken {
                        Text("Free SimpleX name").foregroundColor(theme.colors.secondary).frame(maxWidth: .infinity, alignment: .trailing).padding()
                    }
                    Spacer(minLength: 0)
                    buttons(registration, paid)
                }
                .padding(.bottom, 20)
                .frame(minHeight: g.size.height)
            }
        }
    }

    @ViewBuilder private func header(_ name: String, _ registration: RegistrationStage?, _ paid: Bool) -> some View {
        switch order.stage {
        case let .refused(reference, _) where order.kind.isMoved:
            NamesTitle(text: NSLocalizedString("Not moved", comment: "names title"))
            NamesText(text: NSLocalizedString("The name stays with its name key. To try again, paste the key in Get SimpleX name.", comment: "names text")).padding(.horizontal)
            if reference != nil {
                NameNote(text: NSLocalizedString("If it fails again, contact SimpleX support with the order reference.", comment: "names note"), color: .red)
            }
        case let .refused(reference, refusal):
            let otherOwner = refusal == ownedByOther
            NamesTitle(text: otherOwner ? NSLocalizedString("Not registered", comment: "names title") : NSLocalizedString("Order refused", comment: "names title"))
            NamesText(text: nameRefusalText(refusal)).padding(.horizontal)
            if reference != nil {
                NameNote(text: otherOwner ? NSLocalizedString("Contact SimpleX support with the order reference and the name address.", comment: "names note") : NSLocalizedString("Your code stays with this order. Contact SimpleX support with the order reference.", comment: "names note"), color: .red)
            }
        case let .moving(progress):
            NamesTitle(text: String.localizedStringWithFormat(NSLocalizedString("Moving %@", comment: "names title"), name))
            NamesText(text: NSLocalizedString("You can close this screen. If you leave the app, open it again to finish.", comment: "names text")).padding(.horizontal)
            StepsRow(steps: moveSteps(progress))
            NameNote(text: NSLocalizedString("The name is moved from its name key to this app on this device, at no charge.", comment: "names note"), color: theme.colors.primary)
        default:
            switch registration {
            case .registered where isMoved:
                NamesTitle(text: NSLocalizedString("The name is in your app", comment: "names title"))
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("%@ is yours, controlled by your recovery key. Its name key can no longer be used for it.", comment: "names text"), name)).padding(.horizontal)
                StepsRow(steps: moveSteps(nil))
                NameNote(text: registeredNote(profileName, order.opens, wordsShown), color: .green)
            case let .registered(expiresAt, _):
                NamesTitle(text: String.localizedStringWithFormat(NSLocalizedString("%@ is yours", comment: "names title"), name))
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("Registered until %@.", comment: "names text"), localDate(expiresAt))).padding(.horizontal)
                StepsRow(steps: registrationSteps(registration))
                NameNote(text: registeredNote(profileName, order.opens, wordsShown), color: .green)
            case .taken where paid:
                NamesTitle(text: String.localizedStringWithFormat(NSLocalizedString("%@ was taken", comment: "names title"), name))
                NamesText(text: NSLocalizedString("Someone registered it before your order could.", comment: "names text")).padding(.horizontal)
                StepsRow(steps: registrationSteps(registration))
                NameNote(text: NSLocalizedString("What you paid is kept for another name. For a refund, contact the SimpleX team with its reference.", comment: "names note"), color: .red)
            case .taken:
                NamesTitle(text: NSLocalizedString("Someone registered it first", comment: "names title"))
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("%@ was registered just before your order.", comment: "names text"), name)).padding(.horizontal)
                StepsRow(steps: registrationSteps(registration))
                NameNote(text: NSLocalizedString("Your code wasn't used: the app keeps it for another name.", comment: "names note"), color: .red)
            case let .notRegistered(reason):
                NamesTitle(text: NSLocalizedString("Not registered", comment: "names title"))
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("%@ was not registered: %@.", comment: "names text"), name, notRegisteredText(reason))).padding(.horizontal)
                StepsRow(steps: registrationSteps(registration))
            case .cancelled:
                NamesTitle(text: NSLocalizedString("Cancelled", comment: "names title"))
                NamesText(text: String.localizedStringWithFormat(NSLocalizedString("The order of %@ was cancelled. Contact support with the order reference.", comment: "names text"), name)).padding(.horizontal)
                StepsRow(steps: registrationSteps(registration))
            default:
                NamesTitle(text: String.localizedStringWithFormat(NSLocalizedString("Registering %@", comment: "names title"), name))
                NamesText(text: NSLocalizedString("You can close this screen. If you leave the app, open it again to finish.", comment: "names text")).padding(.horizontal)
                StepsRow(steps: registrationSteps(registration))
                switch registration {
                case let .waiting(registerAfter):
                    let left = max(0, Int(registerAfter.timeIntervalSince(now)))
                    NameNote(text: "\(left / 60):" + String(format: "%02d", left % 60) + "  " + NSLocalizedString("The name is registered when the wait ends.", comment: "names note"), color: theme.colors.primary)
                case .registering:
                    NameNote(text: NSLocalizedString("Registering the name. It is yours in a moment.", comment: "names note"), color: theme.colors.primary)
                case .signAgain:
                    NameNote(text: NSLocalizedString("SimpleX changed the conditions of use. Accept them to complete the registration.", comment: "names note"), color: theme.colors.primary)
                default:
                    NameNote(text: paid ? NSLocalizedString("Payment received. Placing your order.", comment: "names note") : NSLocalizedString("Placing your order. The wait starts once it is in.", comment: "names note"), color: theme.colors.primary)
                }
            }
        }
    }

    private var isMoved: Bool {
        if case .moved = order.kind { true } else { false }
    }

    @ViewBuilder private func buttons(_ registration: RegistrationStage?, _ paid: Bool) -> some View {
        VStack(spacing: 10) {
            switch registration {
            case .taken where searchAnother != nil:
                Button { searchAnother?() } label: { Text(paid ? "Choose another name" : "Search another name") }
                    .buttonStyle(OnboardingButtonStyle())
                Button(action: close) { Text("Close").fontWeight(.medium).foregroundColor(theme.colors.primary) }.frame(height: 22)
            case let .signAgain(terms):
                Button { acceptTerms(terms) } label: { Text("Review conditions") }
                    .buttonStyle(OnboardingButtonStyle())
                Button(action: close) { Text("Close").fontWeight(.medium).foregroundColor(theme.colors.primary) }.frame(height: 22)
            case .registered where !wordsShown:
                Button(action: close) { Text("Close") }
                    .buttonStyle(OnboardingButtonStyle())
                Button(action: saveKey) { Text("Save your key").fontWeight(.medium).foregroundColor(theme.colors.primary) }.frame(height: 22)
            default:
                Button(action: close) { Text("Close") }
                    .buttonStyle(OnboardingButtonStyle())
            }
        }
        .padding(.horizontal, 25)
    }
}

private func nameStateText(_ profileName: String, _ order: NameOrder) -> String {
    if case let .refused(_, refusal) = order.stage {
        if refusal == ownedByOther { return NSLocalizedString("Not registered", comment: "name state") }
        return order.kind.isMoved ? NSLocalizedString("Not moved", comment: "name state") : NSLocalizedString("Order refused", comment: "name state")
    }
    if case .moving = order.stage { return NSLocalizedString("Moving into this app", comment: "name state") }
    switch order.registration {
    case let .registered(expiresAt, shownOn):
        let until = localDate(expiresAt)
        if order.opens == .nothing { return NSLocalizedString("Opens nothing", comment: "name state") }
        switch shownOn {
        case let .another(simplexDomain): return String.localizedStringWithFormat(NSLocalizedString("Replaced by %@", comment: "name state"), simplexDomain)
        case .notShown:
            if case .channel = order.opens { return String.localizedStringWithFormat(NSLocalizedString("Until %@ · not shown on your channel", comment: "name state"), until) }
            return String.localizedStringWithFormat(NSLocalizedString("Until %@ · not shown on your address", comment: "name state"), until)
        case .this: return String.localizedStringWithFormat(NSLocalizedString("Until %@ · opens %@", comment: "name state"), until, opensText(profileName, order.opens))
        }
    case .taken: return NSLocalizedString("Taken", comment: "name state")
    case .notRegistered: return NSLocalizedString("Not registered", comment: "name state")
    case .cancelled: return NSLocalizedString("Cancelled", comment: "name state")
    default: return NSLocalizedString("Registering", comment: "name state")
    }
}

struct NameOrderRow: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var order: NameOrder

    var body: some View {
        Label {
            VStack(alignment: .leading) {
                Text(order.simplexDomain)
                Text(nameStateText(profileName, order)).font(.caption).foregroundColor(theme.colors.secondary)
            }
        } icon: {
            Image(systemName: "at")
        }
    }
}

struct SimplexNamesView: View {
    @EnvironmentObject var names: NamesModel
    var user: User
    var openOrder: (NameOrder) -> Void
    var register: () -> Void
    var showKey: () -> Void

    var body: some View {
        SimplexNamesLayout(profileName: user.displayName, orders: names.orders.filter { !$0.draft }, wordsShown: names.wordsShown, openOrder: openOrder, register: register, showKey: showKey)
    }
}

struct SimplexNamesLayout: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var orders: [NameOrder]
    var wordsShown: Bool
    var openOrder: (NameOrder) -> Void
    var register: () -> Void
    var showKey: () -> Void

    var body: some View {
        List {
            Section {
                ForEach(orders) { order in
                    Button { openOrder(order) } label: {
                        VStack(alignment: .leading) {
                            Text(order.simplexDomain).fontWeight(.medium).foregroundColor(theme.colors.onBackground)
                            Text(nameStateText(profileName, order)).font(.caption).foregroundColor(theme.colors.secondary)
                        }
                    }
                }
            } header: {
                Text("Your names").foregroundColor(theme.colors.secondary)
            }
            Section {
                Button(action: register) { Label("Register a name", systemImage: "plus") }
            }
            RecoveryKeySection(wordsShown: wordsShown, showKey: showKey)
        }
        .navigationTitle("SimpleX names")
    }
}

private struct RecoveryKeySection: View {
    @EnvironmentObject var theme: AppTheme
    var wordsShown: Bool
    var showKey: () -> Void

    var body: some View {
        Section {
            Button(action: showKey) {
                Label {
                    VStack(alignment: .leading) {
                        Text("The key that protects your names").foregroundColor(theme.colors.onBackground)
                        if !wordsShown { Text("Not saved yet").font(.caption).foregroundColor(.orange) }
                    }
                } icon: {
                    Image(systemName: "key.fill").foregroundColor(theme.colors.secondary)
                }
            }
        } header: {
            Text("Your recovery key").foregroundColor(theme.colors.secondary)
        } footer: {
            Text("One key for every profile on this device.").foregroundColor(theme.colors.secondary)
        }
    }
}

struct OwnSimplexNameView: View {
    @EnvironmentObject var names: NamesModel
    var user: User
    var nameOrderId: Int64
    var showKey: () -> Void
    @State private var removing = false

    var body: some View {
        if let order = names.order(nameOrderId) {
            SimplexNameLayout(profileName: user.displayName, order: order, wordsShown: names.wordsShown, copy: { UIPasteboard.general.string = order.simplexDomain }, showKey: showKey, removeName: { removeName(order) })
        }
    }

    private func removeName(_ order: NameOrder) {
        guard case let .registered(expiresAt, _) = order.registration else { return }
        showAlert(
            NSLocalizedString("Remove the name from your address?", comment: "alert title"),
            message: String.localizedStringWithFormat(NSLocalizedString("%@ stays registered until %@. Your contacts will no longer see it on your address.", comment: "alert message"), order.simplexDomain, localDate(expiresAt)),
            actions: {[
                UIAlertAction(title: NSLocalizedString("Remove name", comment: "alert button"), style: .destructive) { _ in remove(order) },
                cancelAlertAction
            ]}
        )
    }

    private func remove(_ order: NameOrder) {
        if removing { return }
        removing = true
        Task {
            do {
                let r = try await apiRemoveOrderName(user.userId, order.nameOrderId)
                await MainActor.run {
                    ChatModel.shared.updateUser(r.user)
                    names.update(userId: r.user.userId, order: r.nameOrder)
                }
            } catch let error {
                await MainActor.run { showNameErrorAlert(error) }
            }
            await MainActor.run { removing = false }
        }
    }
}

struct SimplexNameLayout: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var order: NameOrder
    var wordsShown: Bool
    var copy: () -> Void
    var showKey: () -> Void
    var removeName: () -> Void

    var body: some View {
        let registered: (expiresAt: Date, shownOn: NameShownOn)? = if case let .registered(expiresAt, shownOn) = order.registration { (expiresAt, shownOn) } else { nil }
        List {
            Section {
                HStack {
                    Text(order.simplexDomain).fontWeight(.medium)
                    Spacer()
                    Button("Copy", action: copy).foregroundColor(theme.colors.primary)
                }
                if let registered {
                    NameRow(title: NSLocalizedString("Until", comment: "name row"), value: localDate(registered.expiresAt))
                }
                NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: opensText(profileName, order.opens))
            } footer: {
                switch (registered?.shownOn, order.opens) {
                case let (.another(simplexDomain), _): Text(String.localizedStringWithFormat(NSLocalizedString("Replaced by %@", comment: "name state"), simplexDomain))
                case (.notShown, .address): Text("This name is not shown on your address.")
                case (.notShown, .channel): Text("This name is not shown on your channel.")
                default: EmptyView()
                }
            }
            RecoveryKeySection(wordsShown: wordsShown, showKey: showKey)
            if registered?.shownOn == .this {
                Section {
                    Button(role: .destructive, action: removeName) { Label("Remove name", systemImage: "trash").foregroundColor(.red) }
                }
            }
        }
        .navigationTitle("Your SimpleX name")
    }
}

struct HandSetNameLayout: View {
    @EnvironmentObject var theme: AppTheme
    var profileName: String
    var name: String
    var opens: NameOpens
    var copy: () -> Void
    var moveIn: () -> Void
    var setByHand: () -> Void

    var body: some View {
        List {
            Section {
                HStack {
                    Text(name).fontWeight(.medium)
                    Spacer()
                    Button("Copy", action: copy).foregroundColor(theme.colors.primary)
                }
                NameRow(title: NSLocalizedString("Opens", comment: "name row"), value: opensText(profileName, opens))
            } footer: {
                Text("This name was set by hand: its name key controls it. Move it into this app with its key, and your recovery key controls it.")
            }
            Section {
                Button(action: moveIn) { Label("Move into this app", systemImage: "arrow.down.to.line") }
                Button(action: setByHand) { Label("Change or remove by hand", systemImage: "pencil").foregroundColor(theme.colors.onBackground) }
            }
        }
        .navigationTitle("Your SimpleX name")
    }
}

struct YourRecoveryKeyView: View {
    @State private var words: [String]? = nil

    var body: some View {
        YourRecoveryKeyLayout(words: $words, reveal: reveal)
    }

    private func reveal() {
        authenticate(reason: NSLocalizedString("Your recovery key", comment: "authentication reason")) { laResult in
            switch laResult {
            case .success, .unavailable:
                Task {
                    do {
                        let mnemonic = try await apiExportWalletMnemonic()
                        await MainActor.run {
                            words = mnemonic.split(separator: " ").map(String.init)
                            NamesModel.shared.wordsShown = true
                        }
                    } catch let error {
                        await MainActor.run { showNameErrorAlert(error) }
                    }
                }
            case .failed: break
            }
        }
    }
}

struct YourRecoveryKeyLayout: View {
    @EnvironmentObject var theme: AppTheme
    @Binding var words: [String]?
    var reveal: () -> Void

    var body: some View {
        let hide = { words = nil }
        let primary: (label: LocalizedStringKey, action: () -> Void) = words == nil ? ("Reveal", reveal) : ("Hide", hide)
        NamesStepLayout(
            title: NSLocalizedString("Your recovery key", comment: "names title"),
            primary: primary
        ) {
            NamesText(text: NSLocalizedString("Every name on this device, in every profile, is controlled by this key. Anyone who has it controls them too.", comment: "names text"))
            if let words {
                RecoveryWords(words: words)
            } else {
                VStack(spacing: 6) {
                    ForEach(0..<8, id: \.self) { _ in
                        HStack(spacing: 6) {
                            ForEach(0..<3, id: \.self) { _ in
                                RoundedRectangle(cornerRadius: 4).fill(theme.appColors.sentMessage).frame(height: 22)
                            }
                        }
                    }
                }
            }
            Text("Make sure no one can see your screen.").font(.caption).foregroundColor(theme.colors.secondary)
        }
    }
}

private let previewTerms = NameTermsText(community: false, link: "https://simplex.chat/terms#sha256=00", termsHash: "0x00", text: "You agree not to use a name you control for fraud, to impersonate people or organizations, to store links to illegal content, or to knowingly infringe the rights of others, including trademarks.")

private let previewDay = Date(timeIntervalSince1970: 1861833600)

private func previewOrder(_ stage: NameOrderStage, kind: NameOrderKind = .code(codeShown: "SN8-4K2P7…8HJ52", minLength: 8, years: 5)) -> NameOrder {
    NameOrder(
        nameOrderId: 1,
        simplexDomain: "dynamism.simplex",
        opens: .address,
        account: WalletAddress(accountIndex: 1, keyPath: "m/44'/60'/1'/0/0", address: "0x014f9c09CcEeDEF1B713110d04D3a07d5B5D9b73"),
        kind: kind,
        stage: stage,
        termEnds: previewDay,
        terms: previewTerms,
        createdAt: previewDay
    )
}

private let previewMoveCheck = NameMoveCheck(codeShown: "SN-DWPHS…F5GM5", simplexDomain: "dynamism.simplex", termEnds: previewDay, opens: .address, registrationId: "r1", terms: previewTerms)

struct NamesWelcomeLayout_Previews: PreviewProvider {
    static var previews: some View {
        NamesWelcomeLayout(onContinue: {})
    }
}

struct NameCodeLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameSearchLayout(
            label: .constant("sn8-4k2p7-9qw3e-mx6tr-8hj52"),
            search: nil,
            codeCheck: .prepaid(check: NameCodeCheck(codeShown: "SN8-4K2P7…8HJ52", minLength: 8, years: 5, state: .unused)),
            searchError: nil,
            searching: false,
            onSearch: {},
            onRegister: { _ in }
        )
    }
}

struct NameMoveCodeLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameSearchLayout(
            label: .constant("sn-dwphs-…-f5gm5"),
            search: nil,
            codeCheck: .owner(check: previewMoveCheck),
            searchError: nil,
            searching: false,
            onSearch: {},
            onRegister: { _ in }
        )
    }
}

struct NameSearchLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameSearchLayout(
            label: .constant("dynamism"),
            check: NameCodeCheck(codeShown: "SN8-4K2P7…8HJ52", minLength: 8, years: 5, state: .unused),
            search: NameSearch(simplexDomain: "dynamism.simplex", availability: .available(price: 10000, years: 2)),
            searchError: nil,
            searching: false,
            onSearch: {},
            onRegister: { _ in }
        )
    }
}

struct SetUpKeyLayout_Previews: PreviewProvider {
    static var previews: some View {
        SetUpKeyLayout(createKey: {})
    }
}

struct KeyCreatedLayout_Previews: PreviewProvider {
    static var previews: some View {
        KeyCreatedLayout(words: .constant(nil), showWords: {}, copyWords: {}, onContinue: {})
    }
}

struct NameOrderLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameOrderLayout(profileName: "Alice", order: previewOrder(.draft), accepted: .constant(true), submitting: false, setOpens: { _ in }, showConditions: {}, register: {})
    }
}

struct NamePaidWaitingLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameOrderLayout(profileName: "Alice", order: previewOrder(.browser(linkExpiresAt: previewDay), kind: .paid(price: 10000, years: 2)), accepted: .constant(true), submitting: false, setOpens: { _ in }, showConditions: {}, register: {}, remove: {})
    }
}

struct NameConditionsView_Previews: PreviewProvider {
    static var previews: some View {
        NameConditionsView(terms: previewTerms, openLink: {}, accept: {})
    }
}

struct NameRegisteringLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameRegistrationLayout(profileName: "Alice", order: previewOrder(.placed(registrationId: "r1", registration: .waiting(registerAfter: previewDay + 18))), now: previewDay, wordsShown: false, close: {}, saveKey: {}, searchAnother: {})
    }
}

struct NameRegisteredLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameRegistrationLayout(profileName: "Alice", order: previewOrder(.placed(registrationId: "r1", registration: .registered(expiresAt: previewDay, shownOn: .this))), now: previewDay, wordsShown: false, close: {}, saveKey: {}, searchAnother: {})
    }
}

struct NameTakenLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameRegistrationLayout(profileName: "Alice", order: previewOrder(.placed(registrationId: "r1", registration: .taken)), now: previewDay, wordsShown: true, close: {}, saveKey: {}, searchAnother: {})
    }
}

struct BringInNameLayout_Previews: PreviewProvider {
    static var previews: some View {
        BringInNameLayout(profileName: "Alice", check: previewMoveCheck, accepted: .constant(true), moving: false, showConditions: {}, move: {}, editLinks: {})
    }
}

struct NameMovingLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameRegistrationLayout(profileName: "Alice", order: previewOrder(.moving(progress: .moving), kind: .moved(codeShown: "SN-DWPHS…F5GM5")), now: previewDay, wordsShown: false, close: {}, saveKey: {}, searchAnother: nil)
    }
}

struct NameMovedLayout_Previews: PreviewProvider {
    static var previews: some View {
        NameRegistrationLayout(profileName: "Alice", order: previewOrder(.placed(registrationId: "r1", registration: .registered(expiresAt: previewDay, shownOn: .this)), kind: .moved(codeShown: "SN-DWPHS…F5GM5")), now: previewDay, wordsShown: false, close: {}, saveKey: {}, searchAnother: nil)
    }
}

struct SimplexNamesLayout_Previews: PreviewProvider {
    static var previews: some View {
        NavigationView {
            SimplexNamesLayout(profileName: "Alice", orders: [previewOrder(.placed(registrationId: "r1", registration: .registered(expiresAt: previewDay, shownOn: .this)))], wordsShown: false, openOrder: { _ in }, register: {}, showKey: {})
        }
    }
}

struct SimplexNameLayout_Previews: PreviewProvider {
    static var previews: some View {
        NavigationView {
            SimplexNameLayout(profileName: "Alice", order: previewOrder(.placed(registrationId: "r1", registration: .registered(expiresAt: previewDay, shownOn: .this))), wordsShown: false, copy: {}, showKey: {}, removeName: {})
        }
    }
}

struct HandSetNameLayout_Previews: PreviewProvider {
    static var previews: some View {
        NavigationView {
            HandSetNameLayout(profileName: "Alice", name: "alicebakery.simplex", opens: .address, copy: {}, moveIn: {}, setByHand: {})
        }
    }
}

struct YourRecoveryKeyLayout_Previews: PreviewProvider {
    static var previews: some View {
        YourRecoveryKeyLayout(words: .constant(nil), reveal: {})
    }
}
