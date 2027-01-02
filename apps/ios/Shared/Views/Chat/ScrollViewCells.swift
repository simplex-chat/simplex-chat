//
//  ScrollViewCells.swift
//  SimpleX (iOS)
//
//  Created by Stanislav Dmitrenko on 27.01.2025.
//  Copyright © 2024 SimpleX Chat. All rights reserved.
//

import SwiftUI

protocol ReusableView {
    func prepareForReuse()
}

/// `UIHostingConfiguration` back-port for iOS14 and iOS15
/// Implemented as a `UIView` that wraps and manages a generic `UIHostingController`
final class HostingCell<Hosted: View>: UIView, ReusableView {
    private let hostingController = UIHostingController<Hosted?>(rootView: nil)

    func set(content: Hosted, parent: UIViewController, width: CGFloat) {
        let attach = hostingController.parent !== parent
        if attach { parent.addChild(hostingController) }
        if hostingController.view.superview !== self {
            hostingController.view.backgroundColor = .clear
            hostingController.view.frame = bounds
            hostingController.view.autoresizingMask = [.flexibleWidth, .flexibleHeight]
            addSubview(hostingController.view)
        }
        if attach { hostingController.didMove(toParent: parent) }

        hostingController.rootView = content
        // The hosted view fills the row. Measure it directly at the current list width.
        let size = hostingController.sizeThatFits(in: CGSize(width: width, height: .greatestFiniteMagnitude))
        frame.size = CGSize(width: width, height: size.height)
    }

    func prepareForReuse() {
        //super.prepareForReuse()
        hostingController.rootView = nil
    }
}
