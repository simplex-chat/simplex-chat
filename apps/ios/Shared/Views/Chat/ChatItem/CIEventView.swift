//
//  CIEventView.swift
//  SimpleX (iOS)
//
//  Created by JRoberts on 20.07.2022.
//  Copyright © 2022 SimpleX Chat. All rights reserved.
//
// Spec: spec/client/chat-view.md

import SwiftUI
import SimpleXChat

// Spec: spec/client/chat-view.md#CIEventView
struct CIEventView: View {
    @EnvironmentObject var theme: AppTheme
    @Environment(\.chatLayout) private var chatLayout
    var eventText: Text

    var body: some View {
        eventText
        .if(chatLayout == .terminal) { $0.modifier(terminalLineBox(UIFont.preferredFont(forTextStyle: .caption1), theme.colors.secondary, theme)) }
        .padding(chatLayout == .terminal ? terminalEventPadding : EdgeInsets(top: 4, leading: 6, bottom: 4, trailing: 6))
        .textSelection(.disabled)
        .lineLimit(chatLayout == .terminal ? nil : 4)
    }
}

struct CIEventView_Previews: PreviewProvider {
    static var previews: some View {
        CIEventView(eventText: Text("event happened"))
    }
}
