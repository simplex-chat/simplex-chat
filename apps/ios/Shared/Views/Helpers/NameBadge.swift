//
//  NameBadge.swift
//  SimpleX
//
//  Copyright © 2026 SimpleX Chat. All rights reserved.
//

import SwiftUI
import SimpleXChat

// The badge is sized to a fraction of the font size (em), NOT the font's cap-height metric: the metric
// underestimates the rendered capital letters, so a cap-height-tall badge looks too small. These ratios
// are calibrated visually to match caps - the same constants as the Compose (Android/desktop) app.
private let fontCapHeightRatio: CGFloat = 0.85
// fraction of the badge height pushed below the text baseline (like the undershoot of round letters)
private let badgeBaselineOffsetRatio: CGFloat = 0.05

// A contact/member name with the supporter badge right after it. The name keeps its own styling
// (font, weight, color, even a verification shield concatenated into the Text); the badge is sized to
// the given text style and sits on the name's baseline. Use this everywhere a name may carry a badge.
// Pass onTap to make the badge open the info alert. The badge hides itself for a nil/long-expired badge.
struct NameWithBadge<Name: View>: View {
    let name: Name
    var badge: LocalBadge?
    var textStyle: UIFont.TextStyle = .body
    var via: String? = nil
    var onTap: (() -> Void)? = nil

    init(_ name: Name, _ badge: LocalBadge?, _ textStyle: UIFont.TextStyle = .body, via: String? = nil, onTap: (() -> Void)? = nil) {
        self.name = name
        self.badge = badge
        self.textStyle = textStyle
        self.via = via
        self.onTap = onTap
    }

    var body: some View {
        HStack(alignment: .firstTextBaseline, spacing: 0) {
            name
            NameBadge(badge, textStyle, onTap: onTap)
            if let via {
                MemberViaText(name: via, nameSize: UIFont.preferredFont(forTextStyle: textStyle).pointSize)
            }
        }
    }
}

struct MemberViaText: View {
    var name: String
    var nameSize: CGFloat

    var body: some View {
        Text(verbatim: " " + String.localizedStringWithFormat(NSLocalizedString("via %@", comment: "submember"), name))
            .font(.system(size: nameSize * 0.84))
            .italic()
            .lineLimit(1)
            .layoutPriority(1)
    }
}

// The badge glyph alone, sized to the given text style and sitting on the text baseline in an
// HStack(alignment: .firstTextBaseline). Renders nothing for a nil badge or a long-expired one
// (ExpiredOld); a failed or unknown-key badge shows a warning glyph. Prefer NameWithBadge; use this
// directly only where the name is not a single Text. Pass onTap to open the badge info alert.
struct NameBadge: View {
    var badge: LocalBadge?
    var textStyle: UIFont.TextStyle = .body
    var onTap: (() -> Void)? = nil

    init(_ badge: LocalBadge?, _ textStyle: UIFont.TextStyle = .body, onTap: (() -> Void)? = nil) {
        self.badge = badge
        self.textStyle = textStyle
        self.onTap = onTap
    }

    var body: some View {
        if let badge, badge.status != .expiredOld {
            // the leading padding is the gap to the name; it lives here so an absent badge adds no gap.
            // the alignment guide pushes the badge bottom slightly below the baseline (round-letter undershoot)
            let v = glyph(badge)
                .frame(height: badgeHeight)
                .alignmentGuide(.firstTextBaseline) { $0.height * (1 - badgeBaselineOffsetRatio) }
                .padding(.leading, badgeGap)
            if let onTap {
                v.onTapGesture(perform: onTap)
            } else {
                v
            }
        }
    }

    private var badgeHeight: CGFloat {
        UIFont.preferredFont(forTextStyle: textStyle).pointSize * fontCapHeightRatio
    }

    // the gap to the name, matching the verification shield's gap (textSpace - one space in the name's font)
    private var badgeGap: CGFloat {
        let font = UIFont.preferredFont(forTextStyle: textStyle)
        return (" " as NSString).size(withAttributes: [.font: font]).width
    }

    @ViewBuilder private func glyph(_ badge: LocalBadge) -> some View {
        switch badge.status {
        case .failed, .unknownKey:
            Image(systemName: "exclamationmark.triangle.fill")
                .resizable().scaledToFit()
                .foregroundColor(.orange)
        default:
            Image(badgeImageName(badge.badge.badgeType))
                .resizable().scaledToFit()
                .opacity(badge.status == .expired ? 0.4 : 1)
        }
    }
}

func badgeImageName(_ t: BadgeType) -> String {
    switch t {
    case .legend: "badge-legend"
    case .investor: "badge-investor"
    default: "badge-supporter" // supporter + unknown
    }
}

// The badge as an inline attachment for a UIKit label, for the custom alert where the name is a UILabel
// and the SwiftUI NameBadge can't be used. Sized to the font's cap height with its bottom on the baseline,
// preceded by a space for the gap to the name. Returns nil for a nil/long-expired badge. Mirrors NameBadge's glyph.
func nameBadgeAttachment(_ badge: LocalBadge?, font: UIFont) -> NSAttributedString? {
    guard let badge, badge.status != .expiredOld else { return nil }
    var image: UIImage?
    switch badge.status {
    case .failed, .unknownKey:
        image = UIImage(systemName: "exclamationmark.triangle.fill")?
            .withTintColor(.systemOrange, renderingMode: .alwaysOriginal)
    default:
        image = UIImage(named: badgeImageName(badge.badge.badgeType))
        if badge.status == .expired, let img = image {
            // a recently expired badge is dimmed, matching NameBadge's 0.4 opacity
            image = UIGraphicsImageRenderer(size: img.size).image { _ in
                img.draw(at: .zero, blendMode: .normal, alpha: 0.4)
            }
        }
    }
    guard let image else { return nil }
    let attachment = NSTextAttachment()
    attachment.image = image
    let h = font.pointSize * fontCapHeightRatio
    // text coordinates: a negative y drops the image below the baseline by badgeBaselineOffsetRatio of its height
    attachment.bounds = CGRect(x: 0, y: -h * badgeBaselineOffsetRatio, width: h * image.size.width / image.size.height, height: h)
    let s = NSMutableAttributedString(string: " ") // the gap to the name
    s.append(NSAttributedString(attachment: attachment))
    return s
}

func showBadgeInfoAlert(_ name: String, _ badge: LocalBadge) {
    switch badge.status {
    case .failed:
        showAlert(
            NSLocalizedString("Unverified badge", comment: "badge alert title"),
            message: NSLocalizedString("This badge could not be verified and may not be genuine.", comment: "badge alert")
        )
    case .unknownKey:
        showAlert(
            NSLocalizedString("Badge cannot be verified", comment: "badge alert title"),
            message: NSLocalizedString("The badge is signed with a key that this version of the app does not recognize. Update the app to verify this badge.", comment: "badge alert")
        )
    default:
        // a verified badge's type is signed and can't be faked, so the real (possibly unknown) type name is the title
        let title = badgeTypeName(badge.badge.badgeType)
        if case .investor = badge.badge.badgeType {
            let message = String.localizedStringWithFormat(NSLocalizedString("%@ invested in SimpleX Chat crowdfunding.", comment: "badge alert"), name)
            showAlert(title, message: message) {
                [ UIAlertAction(title: NSLocalizedString("Learn more", comment: "badge alert button"), style: .default) { _ in
                    if let url = URL(string: "https://simplex.chat/crowdfunding") {
                        UIApplication.shared.open(url)
                    }
                  },
                  okAlertAction ]
            }
        } else {
            // supporter, legend and unknown types use the supporter wording
            let supports =
                if badge.status == .expired {
                    String.localizedStringWithFormat(NSLocalizedString("%1$@ supported SimpleX Chat. The badge expired on %2$@.", comment: "badge alert"), name, badge.badge.badgeExpiry.formatted(date: .abbreviated, time: .omitted))
                } else {
                    String.localizedStringWithFormat(NSLocalizedString("%@ supports SimpleX Chat.", comment: "badge alert"), name)
                }
            if noShownBadge() {
                showAlert(title, message: supports) {
                    [ supportSimpleXAlertAction, okAlertAction ]
                }
            } else {
                showAlert(title, message: supports)
            }
        }
    }
}

// verbatim for an unknown type: it is the service's string, and must not be looked up as a localised key
func badgeTypeName(_ t: BadgeType) -> String {
    switch t {
    case .supporter: NSLocalizedString("Supporter", comment: "badge type")
    case .legend: NSLocalizedString("Legend", comment: "badge type")
    case .investor: NSLocalizedString("Investor", comment: "badge type")
    case let .unknown(s): s
    }
}
