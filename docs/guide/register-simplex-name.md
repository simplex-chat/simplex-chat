---
title: Registering a SimpleX name
---

# Registering a SimpleX name

A SimpleX name lets people reach you by typing a short `@name` instead of pasting
a long link. You register the name on a website and add your SimpleX link to it,
then claim the name in the app, to connect it with your SimpleX address or
channel.

A name is optional. It is useful for those who want to be found, such as
channels and businesses. When the app looks up a name, the server sees only a
hash of the name and cannot link the lookup with the address.

> Names currently run on a testing network. The registration page is
> [testing-names.simplex.chat](https://testing-names.simplex.chat) and names end
> in `.testing`. The steps stay the same when the main names launch.
>
> In the app, **How to register a test name** on the SimpleX name screen of [Step
> 4](#step-4-claim-the-name-in-the-app) opens
> [simplex.domains/#testing](https://simplex.domains/#testing). Test names stop
> working in the app when the SimpleX name sale starts, on 12 December 2026 at
> 18:00 UTC. The app counts down to it under **SimpleX name sale starts in**.

## What you need

- A crypto wallet such as MetaMask.
- The SimpleX app.
- A link for the name to open: your **contact address** (for one-to-one chats),
  your **channel link** (to join a channel), or both.

## How it works

Setting up a name takes two parts. On the website you register the name and add
your link, so people can find your link by name. In the app you set the same name
on your profile - to prevent any other names from opening your profile or channel.

![Steps to register a SimpleX name](./diagrams/simplex-name-steps.svg)

## Step 1. Create a wallet

Install MetaMask (browser extension or mobile app) and create a wallet. Write
down your recovery phrase somewhere safe and offline, as anyone with that phrase
controls your names.

On the testing network you need a small amount of test ETH to pay network fees.

## Step 2. Register the name and add your link

Open the registration page and tap **Connect** to link your wallet. Type the
name you want in **Search for a name** and open it. Choose how many years to
register for, then tap **Next**. Names are currently 6 characters or more, and
some names are reserved.

![Register your name and choose the registration period](./images/register-name.png)

On **Create your profile**, paste your SimpleX link into the matching field:

![Create your profile](./images/create-your-profile.png)

- **SimpleX contact** for one-to-one chats. Copy your address from the app
  (**Create SimpleX address**) and paste it here. People reach it with `@name`.
- **SimpleX channel** for a channel. Copy your **Channel link** and paste it here.
  People join it with `#name`.
- **Advanced usage:** fill both to use one name for your chat (`@name`) and your
  channel (`#name`).

Then tap **Next**.

The name is registered in two transactions, at least 60
seconds apart. The first transaction holds only a secret code for the name, not
the name itself, so nobody watching the blockchain can see which name you want.
In the second, the name is revealed and registered. Without these two steps,
someone could see your registration in progress and register the name first.

## Step 3. Check what the app sees

Copy your `#name.testing` (or `@name.testing`). Paste the name into the search
field, or simply type it, and tap **Connect to …**.

The app reports that the name is registered but not yet added to your profile:

> Unconfirmed name. The SimpleX name is registered, but not added to profile.
> Please add it to your address or channel profile, if you are the owner.

This is expected, and confirms the name points at your link. The next step
finishes the setup.

## Step 4. Claim the name in the app

Set the name on the same profile the record points at.

- For your **contact address**, open your SimpleX address, tap **Get SimpleX
  name (BETA)**, then **I already have a name**, enter the full name, for example
  `@name.testing`, and save.
- For your **channel**, open the channel information, tap **Get SimpleX name
  (BETA)** (under **Channel link**), enter the full name, for example
  `#name.testing`, and save.

A name entered without a dot is saved with `.simplex`, so enter it with
`.testing`.

This proves to people who connect to you that `#name.testing` (or `@name.testing`) is your name.

## Step 5. Connect by name

On another device, copy `#name.testing` (or `@name.testing`). Paste the name
into the search field, or simply type it, and tap **Connect to …**. This time
the app connects, and the name shows a check mark next to it.

You can paste the name in your own device too - the app will warn you that it is your own name.

Anyone can now reach you by name, and their app confirms it is really you.

When a contact or a channel has a SimpleX name, its chat info shows the name. A
check mark next to the name means that the app verified it, and a red cross
means that the verification failed. To verify a name, tap **Verify name** next
to it. To verify names automatically when you open the chat info, turn on
**Verify SimpleX names** in **Your privacy** > **More privacy**. It is off by
default.

## Registering a name with a code in the app

A prepaid code from SimpleX registers one name for your contact address or your
channel in the app, without a website or a wallet app. The code pays for the
name: the app shows what it covers and no price.

1. Open your SimpleX address, or the information of a channel you own, and tap
   **Get SimpleX name (BETA)**. Until a name is bought on this device, a welcome
   screen comes first: tap **Continue**.
2. Paste the code into the field, which takes a name, a code or a key, and tap
   **Search**. The app shows the shortest name and the years it covers. Tap
   **Use this code**.
3. Type the name and tap **Search**. When it is available, tap **Register**.
4. The first time, the app creates the key that holds your names on this device:
   tap **Create a new key**. **Show** shows its words: write them down, in
   order, and keep them safe, as anyone with them can take your names. You can
   save them later from the name's screen.
5. On **Check your order**, the name opens your address or your channel; tap
   the cross to register it without a link. Accept the conditions and tap
   **Register with your code**.
6. The name is ordered, then waits about a minute, then is registered. You can
   close the screen; the app finishes when it is open. Once registered, the app
   sets the name on your address or your channel.

When a name you connect to is available, **Register** in its alert opens this
search with the name, already looked up.

If SimpleX changes the conditions of use before the name is registered, the
screen asks you to accept them: tap **Review conditions**, read them and tap
**Accept**; the registration then continues.

For a question about an order, tap the copy icon beside **Order reference**: it
copies the order reference and the name address, which support needs. Never send
the words of your recovery key.

If the name is registered but the name lookup gives it another owner, the
screen says **Not registered**, and the app sets the name nowhere: contact
support with the order reference and the name address.

If someone registers the name just before your order, the screen says so, and
the code stays with your order: tap **Search another name**, type another name,
tap **Search**, then **Register**, accept the conditions and tap **Register with
your code**.

In the terminal app, `/name code <code>` checks a code, `/name search <name>`
shows whether a name is available, `/name register <name> <code>` shows the
order with its conditions and their hash, `/name register <name> <code>
terms=<hash>` registers it, and `/name orders` shows your orders. Add
` nothing` after the code for a name that opens nothing yet.

## Paying for a name in the browser

In the apps without a store payment, and in US store builds, a name is paid on
simplex.domains for the app's own order: no code, no wallet app and no move.

1. Open your SimpleX address and tap **Get SimpleX name (BETA)**, then
   **Continue** on the welcome screen, which shows until a name is bought on
   this device.
2. Type the name and tap **Search**. When it is available, the app shows its
   price for 2 years. Tap **Register**.
3. The first time, the app creates the key that holds your names on this
   device, as with a code.
4. On **Check your order**, accept the conditions and tap **Pay in browser**.
   The page opens with your order: pick card, Bitcoin or Monero and pay. The
   page keeps no key and nothing of the order.
5. Tap **Open in SimpleX**, or return to the app. The order is ordered, waits
   about a minute, then is registered, as with a code.

Until the payment arrives, **Check your order** says that the app is waiting
for it, and the name is not held. **Pay in browser** opens the page again for
the same order, and **Remove order** removes it; a paid order completes without
the app and cannot be removed.

## Bringing in a name bought on simplex.domains

A name bought on simplex.domains comes with a name key, `SN-…`. In the app,
the key moves the name into the app, at no charge: the name
is then controlled by your recovery key, and the key can no longer be used for
it.

1. On simplex.domains, tap **Open in SimpleX**. Or open your SimpleX address,
   tap **Get SimpleX name (BETA)**, paste the name key into the field, tap
   **Search**, then **Continue**.
2. **Bring in a name** shows the name, until when it is registered and what it
   opens. Accept the conditions and tap **Move into this app**.
3. The first time, the app creates the key that holds your names on this
   device, as with a code.
4. The name is released by its key, moved to the app, then shown on your
   address. You can close the screen; the app finishes when it is open.

When the name opens one of your channels, it is moved and shown on that
channel. When it opens another address or channel, or nothing, **Opens** says
so in red and **Move into this app** is off: tap **Edit links on
simplex.domains** and set your address or channel on the name. Saved links
reach the app within a few minutes: the app checks the key again when you
return to it, and **Check again** checks it at once.

If the move is refused, the screen says **Not moved**: the name stays with its
name key, and pasting the key in the search again starts a new move.

A name set by hand, as in [Step 4](#step-4-claim-the-name-in-the-app), is
controlled by its name key. Its row on your address or channel opens **Your
SimpleX name**: **Move into this app** opens the search for its name key, and
**Change or remove by hand** opens the field where it was typed.

In the terminal app, `/name code <key>` shows the name of a name key with the
conditions' hash, and `/_name move <user ID> <key> <hash>` moves it.

## Your names and the recovery key

**Settings** > **SimpleX names** lists the names of the current profile, each
with its state: until when it is registered and what it opens, **Replaced by**
when your address shows another name, or **not shown on your address** after you
removed it. **Register a name** opens the search, after the welcome screen until
a name is bought on this device; with no names, the **SimpleX names** row opens
them the same way. The search lists the profile's names under **Your names**.

Tap a name to see it: **Copy** copies the name, **Until** is the end of its
registration, **Opens** is what it opens. **Remove name** removes the name from
your address: the name stays registered, your contacts no longer see it on your
profile, and people who connect by it see **Unconfirmed name**. To show it
again, set it by hand with **I already have a name**.

**The key that protects your names** opens **Your recovery key**: one key for
every profile on this device. **Not saved yet** shows until you see its words
once. **Reveal** shows the words after the device's check; make sure no one
can see your screen.

## If something doesn't work

| Message | Meaning | Fix |
|---|---|---|
| Unconfirmed name | The name points at a link, but the link's profile does not claim the name yet. | Do step 4: set the name on the profile it points at. |
| Name not found | No name is registered. | Check the spelling, or register it (step 2). |
| No valid link | The name has no contact or channel link. | Add a link to the name on the website, on its **Records** tab. |
| Error saving name | You tried to claim a name that has no matching link on the website. | Add your contact address or channel link to the name, then set the name again. |
| None of your servers are set to resolve SimpleX names | No server in the app is set to resolve names. | In **Network & servers**, open a server operator and turn on **To resolve names**. |

## See also

- [Making connections](./making-connections.md)
- [Chat profiles](./chat-profiles.md)
- [Channel webpage](./channel-webpage.md)
