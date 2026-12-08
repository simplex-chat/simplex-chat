# SimpleX Directory

You can use SimpleX Directory to discover the groups created and registered by other users.

## Searching for groups

SimpleX Directory is available at [simplex.chat/directory](https://simplex.chat/directory/) or via this [onion link](http://isdb4l77sjqoy2qq7ipum6x3at6hyn3jmxfx4zdhc72ufbmuq4ilwkqd.onion/directory/).

You can also connect to SimpleX Directory via [this address](https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok) and send the message containing the words you want to find in the group name or welcome message. You will receive up to 10 groups with the largest number of members in the response, together with the links to join these groups.

Please note that your search queries can be kept by the bot as the conversation history, but you can use incognito mode when connecting to the bot, to avoid correlation with any other communications. See [Privacy policy](https://github.com/simplex-chat/simplex-chat/blob/stable/PRIVACY.md) for more details.

## Adding groups to the directory


### How to add a group

To add a group you must be its owner. How to create a group is described in [Creating a group](https://simplex.chat/docs/guide/secret-groups.md#creating-a-group).

To add a group, you need to connect to the directory service via [this address](https://smp4.simplex.im/a#lXUjJW5vHYQzoLYgmi8GbxkGP41_kjefFvBrdwg-0Ok) from the profile in which you are the group owner: under "Your profile", you need to select that profile, not "Incognito". The app cannot invite a contact connected incognito to groups, so if you connected to the directory service incognito before, you need to delete that contact and connect again. A group created with Incognito on, or joined incognito, cannot be added: you cannot invite contacts to it. Once connected, you can send `/help`, and the service will guide you through the process.

1. Invite SimpleX Service Directory to the group as `admin` member. You can also set the role to `admin` after inviting the directory service. The member who invited the directory service will be the owner of the group record in the directory service.

The directory service needs to be `admin` to provide a good user experience of joining the group, as it will create a new link to join the group, which is expected to be online 99% of the time.

2. The group will need to be approved by the directory service admins. The directory service creates the link to join the group when the group is approved, and sends it to you.

The group is usually approved within 24 hours. Please see below which groups can be added.

Once the group is approved, it will appear in search results together with the link to join it. We recommend adding this link to the group welcome message - adding or removing it does not require a new approval.

You can list all the groups you submitted by sending `/list` to the directory service.

### How to remove the group from the directory

Changing the group profile (e.g., the group name, image, or the text of the welcome message) will remove the group from the search results until the group is approved again by the directory service admins. Adding or removing the directory link in the welcome message does not require a new approval.

If it is undesirable that the service cannot be found in search during this time, please coordinate the time of this change with the directory service admins for quick approval.

Changing the role of the directory service will temporarily remove the group from the search results, and unless you changed the role to the `owner`, it will also permanently disrupt the members that were in the process of connecting to other members via the directory service.

To remove the group from the directory, send `/delete <ID>:<name>` to the directory service, with the ID and name shown by `/list`. You can also remove the directory service from the group - the group will be permanently removed from the search results.

Removing the group does not prevent you from registering the group again in the future.

### Why limit which groups can be added

The reason to restrict the acceptable content is to have a better experience for a wider range of the users, and to comply with the content policies of app distribution channels (App Store, Play Store, etc.), once the directory service is available via the app without additional configuration. To achieve that, the content in the listed groups should be restricted to be generally appropriate.

Doesn't it go against the idea of decentralization and freedom of speech?

We believe it does not, because:

1. The service only restricts the content in the groups that you choose to register – we have no register of all existing groups, and no access to their content.
2. The service itself is open-source, and can be self-hosted, so anybody can run an alternative directory service with the different content policies, or without any policies at all.
3. Freedom of speech should respect legal rights and freedoms of others, so agreeing some boundaries seems necessary.

### Which groups can be added

The below is not the final policy, it is a work in progress.

Currently, the group registration is limited and manual, as we have limited resources to evaluate the content of the groups, so the initial content policy is quite restrictive - we believe it is better to be able to extend what is allowed, than to have to reduce it.

To be "listed in the directory" <sup>\*</sup>, the group must have at least 10 members. Both the group and group owner profiles must include relevant, appropriate, non-offensive avatar images, that do not use the existing trademarks.

Please ONLY submit the groups on the following subjects:
- communications solutions and providers (messengers, social networks, Internet, etc.)
- privacy and security
- cryptocurrencies
- product and software development
- science and technology
- media and entertainment: books, music, movies and games
- politics, society, culture and education

The content in the group must be "appropriate" for the general audience, starting from 12 years old.

The content in the listed groups must:
- be legal for the jurisdiction you are in.
- NOT contain spam and advertising.
- NOT contain violence, calls for violence, calls for public demonstrations, or any other disturbing content.
- NOT contain pornography, nudity, erotic or any sex-related content.
- NOT contain racism, hate speech, or any other content that promotes discrimination.
- NOT contain information about drugs, alcohol, or any other substances.
- NOT contain [NSFW](https://en.wikipedia.org/wiki/Not_safe_for_work) content.
- NOT be offensive – this needs to be clarified.

Group owners are expected to moderate the content in the groups, if members post inappropriate or excessive amount of content and group owners do not moderate it, the group is likely to be removed from the directory.

We reserve the right to not accept the group listing in the directory or cancel its listing, and there may be cases when we can't provide an explanation. We will certainly try to avoid it by communicating with the group owners first.

The combination of display name and full name has to be unique for the listed groups. If a group uses the name or logo of SimpleX, SimpleX network or SimpleX Chat it must be consistent with [Permitted Uses of SimpleX trademark](https://simplex.chat/docs/trademark.md).

Once the group is listed in the directory, the bot will invite you to join the group of the group owners, where you can send any ideas or suggestions for how the groups functionality should evolve, and help steer both the product and the policies.

<sup>\*</sup> "listed" means discoverable via search or any other directory service functions by any connected users other than the user who submitted the registration
