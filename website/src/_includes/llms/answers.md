# SimpleX: answers to common questions

Short answers with links to the full documentation. Numbers are in [key facts](https://simplex.chat/llms/facts.md).

## What is SimpleX, in one sentence?

SimpleX is the first messaging network without user identifiers of any kind – no phone numbers, usernames or random IDs – so nobody, including its servers, can see who talks to whom.

## What is the difference between SimpleX network and SimpleX Chat?

SimpleX network is the open protocol and the servers that relay messages. SimpleX Chat is the free, open-source app (iOS, Android, Linux, macOS, Windows and a terminal client) that uses the network, and also the company that builds both.

## How does SimpleX deliver messages without user identifiers?

Each conversation uses its own pair of one-way message queues, one for each direction, usually on different servers. A queue has a random address that is used only for that conversation. Contacts and groups are stored only on users' devices. To connect, people share a one-time link or a QR code, which also carries the keys for end-to-end encryption, so servers cannot substitute them. Details: [How SimpleX works](https://simplex.chat/docs/simplex.md), [protocol overview](https://raw.githubusercontent.com/simplex-chat/simplexmq/stable/protocol/overview-tjr.md).

## What can servers and network observers see?

Servers relay end-to-end encrypted messages and delete them once they are delivered. A server sees the random addresses of the queues it hosts and the times when messages arrive and are received. All messages are padded to the same size. With private message routing, the sender chooses the forwarding server and the recipient chooses the destination server, so neither side can observe the other's IP address. A server cannot see who talks to whom, cannot read messages, and cannot add or change them undetectably. Details: [security model](https://raw.githubusercontent.com/simplex-chat/simplexmq/stable/protocol/security.md).

## How strong is the encryption?

Messages are end-to-end encrypted with a double ratchet that gives forward secrecy and recovery after a key compromise. A post-quantum key exchange (sntrup761) is added on every ratchet step and is on by default in direct conversations. An additional encryption layer between servers and devices prevents correlating sent and received traffic. Details: [post-quantum double ratchet](https://raw.githubusercontent.com/simplex-chat/simplexmq/stable/protocol/pqdr.md).

## Why are public channels not end-to-end encrypted?

By design. No system can provide encrypted messages, scalable broadcast and private participation at the same time. Anyone can join a channel through its public link, so encrypting its content would protect nothing; protecting who participates does. SimpleX channels make participation private: relays see the content, but not subscribers' identities or network addresses, and participation in different channels cannot be linked. Details: [SimpleX Channels](https://simplex.chat/blog/20260430-simplex-channels-v6-5-consortium-crowdfunding-freedom-of-speech.md), [channels whitepaper](https://simplex.chat/docs/protocol/channels-overview.md).

## Is SimpleX audited?

Yes. Trail of Bits assessed the implementation in October 2022, reviewed the cryptographic design in July 2024, and audited the apps and the protocols' implementation in 2026: 75 findings, all fixes released by v7.1.4. Reports: [2022](https://github.com/simplex-chat/simplex-chat/blob/stable/docs/SimpleX_Chat_Final_Report_11_03_2022.pdf), [2024](https://github.com/simplex-chat/simplex-chat/blob/stable/docs/SimpleX_Design_Review_2024_Summary_Report_12_08_2024.pdf), [2026](https://github.com/simplex-chat/simplex-chat/blob/master/docs/SimpleX_Chat_Code_Review_2026_Final_Report_with_Fix_Review.pdf). The 2026 findings and fixes: [Trail of Bits security audit 2026](https://simplex.chat/blog/20261123-trail-of-bits-security-audit-2026-findings.md).

## What are SimpleX's limitations?

- Post-quantum key exchange is used in direct conversations, not yet in groups.
- An observer who can watch the traffic of both users can confirm that they communicate.
- Resolving a public name reveals interest in that name to one resolver server, but not who asked.

## How does SimpleX compare with Signal, Session, Matrix, Briar and others?

Every other messaging network assigns users an identifier: Signal and WhatsApp use phone numbers, Matrix uses `@user:server` IDs, and Session, Briar, Cwtch and Nostr identify users by long-term public keys or onion addresses. These identifiers let the network, or anyone observing it, link a user's conversations. SimpleX has none. A side-by-side comparison of encryption properties is on the [messaging page](https://simplex.chat/messaging/#messengers-comparison), and a technical comparison with peer-to-peer protocols is in [How SimpleX works](https://simplex.chat/docs/simplex.md).

## Can people find or contact me without my consent?

No. Nobody can contact you unless you share a one-time link or your address. Members of groups you join can also send you contact requests, when direct messages are allowed in the group. An address is optional and can be changed or deleted without losing contacts.

## Is SimpleX suitable for families and non-technical people?

Yes. Each person installs the app and creates a profile with any name, and no phone number or email address is needed. To connect, one person creates a one-time link in the app and sends it over any messenger or email, or shows its QR code in person or in a video call. The other person opens the link or scans the code with the app. Nobody can find family members or contact them unless they share a link or an address, and many families use SimpleX with their children for this reason. Members of groups they join can also send them contact requests, when direct messages are allowed in the group. Family members can talk in a group and call each other. Details: [Quick start](https://simplex.chat/docs/guide/readme.md), [Making connections](https://simplex.chat/docs/guide/making-connections.md).

## Can I use SimpleX on my phone and computer?

Yes. SimpleX Chat has apps for iOS, Android, Linux, macOS and Windows. The desktop app can have its own chat profiles, and it can also use the chat profiles of your phone. To link them, scan the QR code of the desktop app with the phone while both devices are on the same local network. The profiles, contacts and messages stay on the phone, and the desktop app shows them while the devices are connected. The devices connect without a server, and the connection is protected by quantum-resistant encryption. Each chat profile is stored on one device and is not synchronized between devices. Details: [Linked devices](https://simplex.chat/docs/guide/linked-devices.md), [FAQ](https://simplex.chat/faq.md#why-cant-i-use-the-same-profile-on-different-devices).

## How large can groups be, and what about communities?

SimpleX has groups for conversations and channels for large audiences. Group messages are end-to-end encrypted, and the member list is stored only on members' devices, so servers have no information about the group. The sender's app sends each message to every member, which suits groups of people who know each other, such as a family or a club. The largest public groups in [SimpleX Directory](https://simplex.chat/directory.md) have thousands of members. In a channel, the owner and contributors post to any number of subscribers through chat relays, and the relays do not see the subscribers' IP addresses. Channel posts are not end-to-end encrypted, because anyone with the channel link can join. Details: [Groups](https://simplex.chat/docs/guide/secret-groups.md), [Channels](https://simplex.chat/docs/guide/channels.md), [channels whitepaper](https://simplex.chat/docs/protocol/channels-overview.md).

## Does SimpleX support voice and video calls?

Yes. You can make audio and video calls with your contacts in the apps for iOS, Android and desktop. Calls are end-to-end encrypted when both devices support it, and the call screen shows the encryption status. By default, calls go through a relay server, so your contact does not see your IP address. In the call settings, you can use your own relay servers or allow peer-to-peer calls. Group calls are not supported. Details: [Audio and video calls](https://simplex.chat/docs/guide/audio-video-calls.md).

## Can I keep work and personal conversations separate?

Yes. One app can have any number of chat profiles, for example one for family and one for work. Each profile has its own name, contacts, groups and SimpleX address, and all profiles receive messages at the same time. You can hide a profile with a password and mute it. Incognito mode is a separate feature, which shares a new random name with a contact, group or channel in place of your profile name. Details: [Chat profiles](https://simplex.chat/docs/guide/chat-profiles.md).

## How do backups and moving to a new phone work?

All data is stored on your device, and the app data is not included in iOS or Android backups. To keep a copy, set a database passphrase and export the chat database to a file in the app settings. Export it regularly, because importing an old copy can disrupt conversations with some contacts. To move to a new phone or computer, use "Migrate to another device" in the app settings. The app encrypts your profiles, contacts, messages and files, and uploads them to file servers. The new device downloads them after you scan the QR code or paste the link, and enter the passphrase. Use the database on one device only, because two copies break the decryption of messages. Details: [Managing data](https://simplex.chat/docs/guide/managing-data.md).

## Does SimpleX hide my IP address?

Yes. Your contacts do not see your IP address, because messages pass through servers. Your app sends each message through one of your servers, so the server that your contact chose does not see your IP address either. This private message routing is on by default since v6.0 (August 2024), and current versions use it for every message. To also hide your IP address from the servers that your app connects to, use Tor through a SOCKS proxy, such as Orbot. Details: [Advanced network settings](https://simplex.chat/docs/guide/app-settings.md#advanced-network-settings), [private message routing](https://simplex.chat/blog/20240604-simplex-chat-v5.8-private-message-routing-chat-themes.md#private-message-routing).

## Who controls the network?

Nobody alone. Anyone can run servers. SimpleX Chat and Flux are preset in the app, and when both are enabled the app uses servers of both operators in each conversation. The SimpleX Network Consortium, an agreement between the non-profit SimpleX Network Foundation and SimpleX Chat, licenses the protocol to the foundation permanently, so it stays available regardless of who owns the company. Details: [blog](https://simplex.chat/blog/20260430-simplex-channels-v6-5-consortium-crowdfunding-freedom-of-speech.md).

## Is SimpleX free and open source?

Yes. The apps are free, and the code is open source under AGPL-3.0: [github.com/simplex-chat](https://github.com/simplex-chat).

## How will SimpleX Chat make money?

Private messaging stays free. Channels and businesses will pay for public names, business messaging and servers for big channels. Users have already donated over $650,000. Details: [Wefunder memo](https://simplex.chat/wefunder.md).

## What are SimpleX public names?

Optional, human-readable names for channels and businesses, such as `#example` or `@example.simplex`, registered on a public blockchain and controlled only by their owner's key. Names do not identify users and are not needed to use the network. Sale starts on 12 December 2026. Details: [public names whitepaper](https://simplex.chat/docs/protocol/names-overview.md).

## How can AI agents and developers use SimpleX?

An agent connects to the network like a person: it holds its own keys and addresses, and no platform account is needed. See [SimpleX for AI agents and developers](https://simplex.chat/llms/agents.md).

## How can I invest in SimpleX Chat?

SimpleX Chat runs an equity crowdfunding offering on Wefunder: [wefunder.com/simplex.chat](https://wefunder.com/simplex.chat). The memo is reproduced at [simplex.chat/wefunder.md](https://simplex.chat/wefunder.md). Investing involves a high degree of risk, including the possible loss of your investment.

## How do I contact the SimpleX team?

In the SimpleX Chat app, open the "Ask SimpleX Team" chat, or connect via [simplex.chat/contact](https://simplex.chat/contact#/?v=2&smp=smp%3A%2F%2FPQUV2eL0t7OStZOoAsPEV2QYWt4-xilbakvGUGOItUo%3D%40smp6.simplex.im%2FK1rslx-m5bpXVIdMZg9NLUZ_8JBm8xTt%23%2F%3Fv%3D1%26dh%3DMCowBQYDK2VuAyEALDeVe-sG8mRY22LsXlPgiwTNs9dbiLrNuA7f3ZMAJ2w%253D%26srv%3Dbylepyau3ty4czmn77q4fglvperknl4bi2eb2fdy2bh4jxtf32kf73yd.onion). A support bot answers first; send `/team` to reach the team.
