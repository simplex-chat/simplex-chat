//
//  DeveloperView.swift
//  SimpleX (iOS)
//
//  Created by Evgeny on 26/03/2023.
//  Copyright © 2023 SimpleX Chat. All rights reserved.
//

import SwiftUI
import SimpleXChat

struct DeveloperView: View {
    @EnvironmentObject var theme: AppTheme
    @AppStorage(DEFAULT_DEVELOPER_TOOLS) private var developerTools = false
    @AppStorage(GROUP_DEFAULT_CONFIRM_DB_UPGRADES, store: groupDefaults) private var confirmDatabaseUpgrades = false
    @AppStorage(GROUP_DEFAULT_E2E_VERSION_4, store: groupDefaults) private var e2eVersion4 = false
    @State private var hintsUnchanged = hintDefaultsUnchanged()
    @State private var simplexLinkMode = privacySimplexLinkModeDefault.get()

    @Environment(\.colorScheme) var colorScheme

    var body: some View {
        VStack {
            List {
                Section {
                    ExternalLink(destination: URL(string: "https://github.com/simplex-chat/simplex-chat")!) {
                        ZStack(alignment: .leading) {
                            Image(colorScheme == .dark ? "github_light" : "github")
                                .resizable()
                                .frame(width: 24, height: 24)
                                .opacity(0.5)
                                .colorMultiply(theme.colors.secondary)
                            Text("Install SimpleX Chat for terminal")
                                .padding(.leading, 36)
                        }
                    }
                    NavigationLink {
                        TerminalView()
                    } label: {
                        settingsRow("terminal", color: theme.colors.secondary) { Text("Chat console") }
                    }
                    settingsRow("lightbulb.max", color: theme.colors.secondary) {
                        Button("Reset all hints", action: resetHintDefaults)
                        .disabled(hintsUnchanged)
                    }
                    settingsRow("chevron.left.forwardslash.chevron.right", color: theme.colors.secondary) {
                        Toggle("Show developer options", isOn: $developerTools)
                    }
                } header: {
                    Text("")
                } footer: {
                    ((developerTools ? Text("Show:") : Text("Hide:")) + textSpace + Text("Database IDs and Transport isolation option."))
                        .foregroundColor(theme.colors.secondary)
                }
                
                if developerTools {
                    Section {
                        settingsRow("internaldrive", color: theme.colors.secondary) {
                            Toggle("Confirm database upgrades", isOn: $confirmDatabaseUpgrades)
                        }
                        NavigationLink {
                            StorageView()
                                .navigationTitle("Storage")
                                .navigationBarTitleDisplayMode(.large)
                        } label: {
                            settingsRow("internaldrive", color: theme.colors.secondary) { Text("Storage") }
                        }
                        settingsRow("lock.shield", color: theme.colors.secondary) {
                            Toggle("Use encryption version 4", isOn: $e2eVersion4)
                        }
                        .onChange(of: e2eVersion4) { on in
                            setE2EVersion4(on)
                        }
                    } header: {
                        Text("Developer options")
                    } footer: {
                        Text("For testing. New connections and repairs with apps that also use it are made with version 4 and its security code. All connections are kept when it is turned off.")
                            .foregroundColor(theme.colors.secondary)
                    }
                }
                Section("Deprecated options") {
                    settingsRow("link", color: theme.colors.secondary) {
                        Picker("SimpleX links", selection: $simplexLinkMode) {
                            ForEach(
                                SimpleXLinkMode.values + (SimpleXLinkMode.values.contains(simplexLinkMode) ? [] : [simplexLinkMode])
                            ) { mode in
                                Text(mode.text)
                            }
                        }
                    }
                    .frame(height: 36)
                    .onChange(of: simplexLinkMode) { mode in
                        privacySimplexLinkModeDefault.set(mode)
                    }
                }
            }
        }
    }
    
    private func resetHintDefaults() {
        for def in hintDefaults {
            if let val = appDefaults[def] as? Bool {
                UserDefaults.standard.set(val, forKey: def)
            }
        }
        for def in hintGroupDefaults {
            if let val = groupAppDefaults[def] as? Bool {
                groupDefaults.set(val, forKey: def)
            }
        }
        hintsUnchanged = true
    }
}

private func hintDefaultsUnchanged() -> Bool {
    hintDefaults.allSatisfy { def in
        appDefaults[def] as? Bool == UserDefaults.standard.bool(forKey: def)
    } && hintGroupDefaults.allSatisfy { def in
        groupAppDefaults[def] as? Bool == groupDefaults.bool(forKey: def)
    }
}

func setE2EVersion4(_ on: Bool) {
    do {
        try apiSetE2EVersion4(on)
        e2eVersion4GroupDefault.set(on)
    } catch let error {
        logger.error("setE2EVersion4 apiSetE2EVersion4 error: \(responseError(error))")
        showErrorAlert(error, NSLocalizedString("Error changing setting", comment: "alert title"))
    }
}

struct DeveloperView_Previews: PreviewProvider {
    static var previews: some View {
        DeveloperView()
    }
}
