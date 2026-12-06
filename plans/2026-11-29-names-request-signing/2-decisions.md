# Requests about names, signed on the transport layer: decisions

The owner's decisions that bind this plan, for the agents who implement and review it. Each entry: the decision, its date, its place, the owner's words, and the principles and rules of part 1 it shapes. "Item" is the message number in the owner's conversation with the agents.

## Signatures

### D1. Signatures outside the data, on the transport layer, bound to each channel's session
- Decision: every request is signed outside its data, on the transport layer. The page binds its requests to a session value the service returns, which each request signs over. The app binds its requests with SMP's service request, as it exists.
- Date: 2026-11-29
- Place: SimpleX channel, item 18183
- Words: "Page and RPC can use different signature mechanisms, but they must put signature outside of data, on transport layer so that all requests are signed."; "The way to bind request to the page, so it cannot be re-sent from another page is session cookie that the page returns and that must be signed over."; "The way to bind to SMP RPC is what already exists."
- Shapes: P1, R1, R2

### D2. The service verifies the chain signatures before it relays them
- Date: 2026-11-29
- Place: SimpleX channel, item 18189
- Words: "no, the service must of course verify them before passing them on"
- Shapes: R5

### D3. Badge invoices stay as they are
- Date: 2026-11-29
- Place: SimpleX channel, item 18192
- Words: "no, badge invoices should stay as is"
- Shapes: R6

### D19. A binding expires at most 24 hours ahead; the page binds for 1 hour (Q5)
- Decision: the service refuses a binding expiring more than 24 hours ahead; the page binds for 1 hour and binds again with 5 minutes left.
- Date: 2026-11-29
- Place: SimpleX channel, item 18519
- Words: "ok"
- Shapes: part 3, sections 2 and 4

### D20. An order link is checked against the orders the browser holds (Q3)
- Decision: a name code added to the page has its order recovered then, so a link is checked against the browser's records only: a held order is read with its code, any other link shows "The name code is not in this browser"; nothing is tried at the link.
- Date: 2026-11-29
- Place: SimpleX channel, item 18517
- Words: "\"Trying\" is a bad idea. When name is added to the page, it should try to recover its order, and if not recovered, should be added anyway, so the link should only check agains one name or none, there is no need to try - all known orders will be known without trying."
- Shapes: R1; part 3, sections 3 and 6

### D21. A name code without an order is kept, in this stage
- Decision: superseded by D34.
- Date: 2026-11-29
- Place: SimpleX channel, items 18517 and 18532
- Words: "if not recovered, should be added anyway" (item 18517); "no, I think in the same, it's a simple change. The name without order should be possible to add I think. What if we lose orders?" (item 18532)
- Shapes: part 3, section 6

### D22. One session per page load (Q4)
- Decision: the page asks for one session per load and signs the requests of every name code over it; sessions per name would hide nothing the connection does not already show.
- Date: 2026-11-29
- Place: SimpleX channel, items 18518 and 18576
- Words: "An interesting question, but not sure. Why not per name?" (item 18518); "aren't they linked on transport level anyway? we don't really control if browser uses the same socket or different" (item 18576)
- Shapes: part 3, sections 3 and 4

### D23. The binding is an EIP-191 message of the name key
- Decision: the name key signs the binding as an EIP-191 personal message the client builds, not as EIP-712 typed data.
- Date: 2026-11-29
- Place: SimpleX channel, item 18549
- Words: "looks like you are trying to use some abstraction that simply doesn't fit this case"
- Shapes: part 1, section 5; part 3, section 4

### D24. The service verifies the request's signature with the binding's key (Q7)
- Decision: the request signature is verified against the public key the binding names; simplexmq's secp256k1 module gains key parsing and signature verification for it.
- Date: 2026-11-29
- Place: SimpleX channel, items 18580 to 18586
- Words: "I am surprised it's even possible. It effectively means that signature is self-verifying? isn't it weird?" (item 18580); "but then you do key recovery instead of signature verification?" (item 18582); "you have key, you have signature, you must verify it" (item 18586)
- Shapes: part 3, sections 4 and 6

### D25. Both APIs work; the old requests keep their paths
- Decision: the old requests keep working with no disruption, on their paths and payloads; the new form is D32's. D32 and D35 refine it: the new form has a path of its own, `POST /api/names`.
- Date: 2026-11-29
- Place: SimpleX channel, items 18616 and 18619
- Words: "you propose to completely change API and to make it non-backward compatible? how are you going to deal with people who already have page loaded, and how are you going to deal with the state in the existing pages of users' browsers?" (item 18616); "yes, we cannot have any disruption, so both APIs must work. It's simpler to do by extending existing paths payloads than by having different paths" (item 18619)
- Shapes: R1, P4; part 3, sections 1 and 4

### D26. The binding's bytes use simplexmq's Encoding, its text StrEncoding
- Decision: the binding is encoded with the Encoding class, and sent in JSON or text with StrEncoding, the standard encoding of positional parameters; no other encoding is made up for it.
- Date: 2026-11-29
- Place: SimpleX channel, items 18609 and 18613
- Words: "we have Encoding class, we should just use it on haskell side, and it's easy to support on page side for binary encoding. If we need base64 encoding to send it as part of JSON or text, we can use StrEncoding class. It provides our standard approach to encoding positional parameters" (item 18609); "you are trying to invent some other encoding it seems" (item 18613)
- Shapes: part 3, section 4

### D27. Open pages, stored state and orders in flight keep working
- Decision: pages opened before the deploy keep working with the new service; what browsers store now works with the new page; orders in flight keep working.
- Date: 2026-11-29
- Place: SimpleX channel, item 18626
- Words: "opened pages must continue working with the new service."; "current browser state must work with the new page code."; "in-flight orders must not stop working."
- Shapes: R9, R10, R11

### D28. Signatures are validated in a layer between the router and the handlers
- Decision: every signature check of a request, old or new, moves out of the handlers into one layer between the router and the handlers, so the same handlers serve both forms.
- Date: 2026-11-29
- Place: SimpleX channel, items 18636 and 18638
- Words: "and currently where are the signatures validated - in controller layer or in router layer" (item 18636); "which means it's cleaner to change controller layer to move all signature validation either to router or to an additional layer between router and controller (handlers), so that controller can be used for both old and new API" (item 18638)
- Shapes: part 3, sections 1 and 6

### D29. The move of the signature checks is a pull request of its own
- Decision: moving today's signature checks into the layer between the router and the handlers is a separate pull request, with no change of behaviour or tests, before the new form.
- Date: 2026-11-29
- Place: SimpleX channel, items 18640 to 18647
- Words: "this will be a mechanical change that would not change any tests at all" (item 18640); "and this change would introduce types that will be used directly in new router when signature is validated once" (item 18643); "not commit, I propose to make it a separate PR" (item 18646); "we're dealing with deployed service, we need to tread carefully here" (item 18647)
- Shapes: part 3, section 8

### D30. Request keys are Ed25519 on the page too
- Decision: the page's request key is Ed25519, as the app's, from the `@noble/curves` package the page already uses; the service verifies every request signature with simplexmq's Ed25519, and the binding names an Ed25519 key. This replaces the page's secp256k1 request key of D4, and simplexmq needs no change.
- Date: 2026-11-29
- Place: SimpleX channel, items 18662 to 18673
- Words: "don't we have secp256k1 encoding/verification already? if not, should we maybe use Ed25519?" (item 18662); "or Ed25519 is bad for browser?" (item 18667); "ah, you mean we already use these curves package?" (item 18671); "ok, then it simplifies service too as request key and signature is always Ed25519" (item 18673)
- Shapes: R3; part 1, sections 4 and 5; part 3

### D31. The handlers take the address and the order's fields separately; the legacy request type is renamed in place
- Decision: master's `OrderRequest` is renamed `LegacyOrderRequest` in place with its fields unchanged; `OrderFields` keeps its name, as it may disappear and is not a request; every check of a legacy signature and its timestamp is in one layer between the router and the handlers; the handlers take the verified address and the `OrderFields` separately; structure changes as little as possible, and copies between types are made only in legacy code.
- Date: 2026-11-29
- Place: SimpleX channel, items 18780 to 18941
- Words: "My expectation was that OrderRequest wouldn't change (maybe renamed to LegacyOrderRequest), and controller would work with OrderFields renamed to OrderRequest" (item 18780); "all legacy signature validations should effectively move to one place and controller layer (handler should deal with clean verified types" (item 18782); "OrderRequest should stay where it is with zero change to fields, but renamed" (item 18789); "OrderFields should stay where they are but also renamed" (item 18791); "you have to avoid structural changes as much as possible, with forward looking semantics changes" (item 18799); "Legacy is cleaner I think" (item 18806); "this is legacy code that will be stripped on the subsequent release, so we don't need to maintain bad design if we think it's bad" (item 18925); "so copying in legacy code is not a problem" (item 18927); "sorry, not wrapper, but address and order separate" (item 18941); "and no point renaming OrderFields, as this type might just disappear, and if not, it's certainly not \"request\"" (item 18970)
- Shapes: part 3, sections 1 and 6

### D32. The new form uses one command type in both APIs, routed by the command
- Decision: the new form's requests are one command type, the same on the page and in the SMP service API, routed by the command rather than by path; the address travels beside the order, not inside it.
- Date: 2026-11-29
- Place: SimpleX channel, items 18929 to 18941
- Words: "Unless we land the page API shape to sum type shape we are going to use in service" (item 18929); "in which case it's the same type used in both APIs without routing by path" (item 18932); "That justifies keeping the wrapper in handlers" (item 18936); "sorry, not wrapper, but address and order separate" (item 18941)
- Shapes: P4; part 3, sections 1 and 4

### D33. The old request forms are removed in a later pull request (Q10)
- Decision: the old requests are removed once no page loaded before the change can be in use; the date is decided then.
- Date: 2026-11-30
- Place: SimpleX channel, item 20109
- Words: "yes, obviously"
- Shapes: R9, R11

### D34. Only a name code with an order is added (Q11)
- Decision: a name code is added to the page only when find lists its order, as the page does now; a code whose find lists no order is refused with "No order was found for this name code". This supersedes D21.
- Date: 2026-11-30
- Place: SimpleX channel, item 20104
- Words: "let's not allow it for now, and only allo w adding names bought via the service"
- Shapes: part 3, sections 3 and 6

### D35. Every parameter is in the body of one endpoint (Q12)
- Decision: the new form has one path, and every parameter of a command is in the request's body.
- Date: 2026-11-30
- Place: SimpleX channel, item 20113
- Words: "yes, all requests parameters are in body, no need to pass anything in URI. REST semantics is just a stupid convention that's good for UI, and not needed for API"
- Shapes: part 3, section 4

### D36. The request key signs the prefixed encoding of the session, method, path and body, with no digest
- Decision: the request key signs `"SimpleX names request" <> smpEncode (session, "POST", path, Large body)` with Ed25519, which hashes the message itself.
- Date: 2026-11-30
- Place: SimpleX channel, items 20115 to 20125
- Words: "yes, keep path just in case. I see no reason to SHA inside, I'd sha outside." (item 20115); "and you need prefix" (item 20117); "I think signature algorithm does digest internally anyway, right? why digest separately?" (item 20122); "ok" (item 20125)
- Shapes: part 3, section 4

### D37. The name key signs the binding with a prefix
- Decision: the name key signs, as an EIP-191 message, `"SimpleX names binding" <> smpEncode (owner, key, EncList keyScope, expires)`.
- Date: 2026-11-30
- Place: SimpleX channel, items 20127 and 20135
- Words: "proceed" (item 20127); "ah that bidning? ok" (item 20135)
- Shapes: part 3, section 4

### D38. A name code added to the page recovers all of its orders
- Decision: a name code added in Check your code adds every order it opens, not one, and each older invoice of the code leads to the order made after it; entered from an order's link, the code opens that order when it is one of its own. An order made later in another browser shows "The name code is not in this browser" until the code is entered again. This refines D20.
- Date: 2026-11-30
- Place: SimpleX channel, item 21613
- Words: "yes, if name code is correct, order should be recovered of course in any browser - it's the whole point"
- Shapes: part 3, section 6

### D39. The names endpoint limits a client before it reads the body
- Decision: every `POST /api/names` takes one token of a per-client limit at the route, 120 a minute, before its body is read; for a malformed request, the parser's message is logged, cut to 120 characters and escaped. D43 refines the limit.
- Date: 2026-11-30
- Place: SimpleX channel, item 21855
- Words: "> a per-client limit at the route before the body is read, with the logged text escaped and shortened. ok"
- Shapes: part 3, section 4

### D40. A reveal for an unknown id with a malformed body is answered 400
- Decision: the reveal's body is read before its order, so a malformed or oversized body for an unknown id is answered `400 bad_request`, not `404 not_found`.
- Date: 2026-11-30
- Place: SimpleX channel, item 20497
- Words: "> Recommendation: accept the 400. ok, sure"
- Shapes: part 3, opening paragraph

### D41. The handlers compare the order's owner with the request's
- Decision: the handlers that read an order compare its owner with the binding's owner, so the order is read once; the layer checks the session, binding and signature only.
- Date: 2026-12-01
- Place: SimpleX channel, item 22578
- Words: "on handlers - yes, what you did makes sense, double read is worse"
- Shapes: part 3, sections 1 and 6

### D42. JSON instances use standard encodings; the payment method's is its text form
- Decision: JSON instances are derived or built on a type's `StrEncoding` or `TextEncoding`, as docs/contributing/CODE.md states; the JSON of `ServicePaymentMethod` is its text form, `card`, `btc` or `xmr`, in the names requests, the web requests and the badge RPC.
- Date: 2026-12-01
- Place: SimpleX channel, items 22564, 22670 and 22693
- Words: "fix json instances"; "add one line to contributing that as much as possible, standard encodings must be used" (item 22564); "if badge RPC is not used for invoices yet, it can change of course" (item 22670); "> My proposal is to make ServicePaymentMethod's own JSON its text form ok" (item 22693)
- Shapes: part 3, sections 1 and 4

### D43. Every per-client limit counts one network, with higher values
- Decision: every per-client limit counts the requests of one IPv4 /24 or IPv6 /48 network, as the checkout limit does. The limits a minute: session 50, names 240, read 120, create 20, search 60, preview 40, code 20, find 10, records 20. The checkout limit and the ceilings shared by all clients are unchanged. This refines D39.
- Date: 2026-12-01
- Place: SimpleX channel, items 23164 to 23246
- Words: "ok, agreed with per-network limit in all cases. Make it 50 just in case" (item 23164); "yes, but I'd losen them a bit - list all limits as now, and what you propose" (item 23209); "agreed, and do fixes" (item 23246)
- Shapes: part 3, section 4

### D17. A page session expires 1 hour after its last request
- Decision: every request, polls included, extends the session; it has no hard limit.
- Date: 2026-11-29
- Place: SimpleX channel, items 18358 and 18362
- Words: "or you mean while it's polling it's extended? maybe" (item 18358); "ok 1 hour it is then" (item 18362)
- Shapes: R2

## Keys

### D4. An Ethereum request key on the page, Ed25519 in the app
- Decision: the name key does not sign values the service supplies; requests are signed by a request key that the name key binds, secp256k1 on the page and Ed25519 in the app. The derivation the owner first asked for is replaced by random keys (D13).
- Date: 2026-11-29
- Place: SimpleX channel, item 18194
- Words: "I think it's ok to use Ethereum key for the page and Ed25519 in the service, derived from the same name's key. We don't have Ed25519 in the page now, and there is no reason to bring it there I think."; "So a safer approach would be to derive another key from the name key so that service is given a public key it can validate."
- Shapes: P2, R3

### D5. Each name has its own request keys, never shared between names
- Date: 2026-11-29
- Place: SimpleX channel, item 18199
- Words: "I think request/order key, that is used for transport layer, whichever it is, RPC or page, should be derived from name key. If we use the same key for all names we would link them, right."; "service needs eb able to prove that request public key it receives with request is derived from name key/address."
- Shapes: P3, R3

### D6. The name key signs no requests
- Date: 2026-11-29
- Place: SimpleX channel, item 18201
- Words: "Request private key must of course leak name private key, but we neither store it separately nor need to store it at all - it can be rederived on each request. Storing it next to name key is also ok. The only key hygiene we need is that name key is not used to sign requests, but we can't have unrelated key sign requests"
- Shapes: P2, P3

### D7. The name key binds the request key with a message the client builds
- Date: 2026-11-29
- Place: SimpleX channel, item 18205
- Words: "no, it's possible too, as it's a client chosen message, and it can work in the page too. As long as name key is not used to sign arbitrary messages from the service (e.g., session ID), it's not a big problem I think?"
- Shapes: P2, R4

### D8. The binding goes with every request
- Date: 2026-11-29
- Place: SimpleX channel, item 18227
- Words: "I'd put it in all requests"
- Shapes: R4

### D11. Request keys need not be constant; the service stores none
- Decision: a request key need not be the same or constant, and the service stores none. The page pays an order the app placed with such a key, which the app gives it.
- Date: 2026-11-29
- Place: SimpleX channel, item 18252
- Words: "we agreed that each request is signed with key bound to name key, there is no need for this key to be the same or even constant or even stored in the service I think - I'd keep this key ephemeral. App and page can store it, tbd later."
- Shapes: R3, R7

### D12. The plan states why the name key signs no requests
- Date: 2026-11-29
- Place: SimpleX channel, item 18254
- Words: "I also think the plan has to be explicit about key hygiene point - why it's bad to sign with the name key as it happens now"
- Shapes: part 1, section 1; P2

### D13. Request keys are random and ephemeral, bound with an expiry
- Decision: a request key is random, made when needed and held in memory only; the name key's binding of it carries an expiry, so a leaked request key is bound in time. This replaces the derivation the owner first asked for, at item 18271, because the app holds only entropy: a random key needs no storage either.
- Date: 2026-11-29
- Place: SimpleX channel, items 18273, 18286 and 18288
- Words: "it's ephemeral only from service point of view" (item 18273); "maybe you are right, and it can be properly ephemeral?" (item 18286); "ok, agreed, this way leaked request key is time bound" (item 18288)
- Shapes: R3, R4

### D14. The binding travels in a names request, which both channels sign whole
- Decision: every request about a name is a `NameRequest` of the binding and the command, the page's body and the app's payload alike; the page's headers carry the session and the signature only; the request key signs the whole request, its binding and itself included, on both channels; the outer envelope of service requests is unchanged.
- Date: 2026-11-29
- Place: SimpleX channel, items 18320 and 18322
- Words: "or maybe we do - it can be a field in request bodies. I'd not put it in outer envelope. Or maybe name-specific envelope. The key in RPC has to sign the whole request though, including itself and binding. Why don't we do the same in page request then?" (item 18320); "we then don't need header for binding, the page payload is NameRequest" (item 18322)
- Shapes: P4, R4; part 1, section 5

### D15. A binding names the commands its key may make
- Decision: `keyScope :: [NameCommandTag]` in the binding, `[]` allowing every command; an unknown tag is kept, for extensibility, so a scope never shrinks to `[]` by decoding.
- Date: 2026-11-29
- Place: SimpleX channel, items 18354, 18356 and 18360
- Words: "So you are proposing a sum type for operations, and pass array of these elements to name allowed operations in the binding, with empty array meaning all allowed (which would be the case for key used in RPC)?" (item 18354); "this is isomorphic to array, and I'd call it keyScope :: [NameCommandTag], with [] meaning all allowed. No need to have a sum type." (item 18356); "yes, we can allow unknown for extensibility" (item 18360)
- Shapes: R7, R8

### D16. A link's binding lasts 2 hours or more
- Decision: the binding of the key the app hands to the page outlives the invoice the page requests with it; invoices last an hour.
- Date: 2026-11-29
- Place: SimpleX channel, item 18356
- Words: "For expiry - 1 hour is our invoice expiry, I'd make it at least 2 hours then."
- Shapes: R7

## Scope

### D9. The page's API is redesigned, with one set of request types, and every order request signed
- Date: 2026-11-29
- Place: SimpleX channel, item 18222
- Words: "So yes, we need to redesign page API to 1) separate request signing from data - propose how, briefly 2) to separate request signing key from name key, and bind it. The reason to still derive request key from name key is that one name key leads to ability to make requests for that key."; "Ideally, we need the schemes that would use the same types in RPC and page requests"; "as a side effect we can also start signing all order requests, so that order ID is insufficient to retrieve order data, name key is required."
- Shapes: P4, R1

### D10. This work comes before names in the apps; the open page and service pull requests are reworked to it
- Decision: this plan is implemented before names in the apps (simplex-chat/simplex-chat#8355); the request signing of simplex-chat/simplex.domains#33 and simplex-chat/simplex-chat#8344 is reworked to it, and those pull requests do not merge as they are.
- Date: 2026-11-29
- Place: SimpleX channel, items 18229 and 18231
- Words: "yes, they won't be merged, we will rework them later." (item 18229); "this has to be done and implemented before we can proceed to in-app names" (item 18231)
- Shapes: the order of work

### D18. This stage is the page and the service; the app follows
- Decision: part 3 specifies the service and the page only, with no change for the app; the page changes merge first, then the rest of the page's hardening, then the app; open questions are flagged with their recommendations, and the work follows the recommendations without waiting for answers.
- Date: 2026-11-29
- Place: SimpleX channel, item 18385
- Words: "yes, write a detailed implementation plan, then proceed to reworking the service and page to support requests. Any changes for the app are not needed at this stage, and the plan must not include them, we will merge page changes first, then the remaining page hardening, then the app."; "Flag all questions with their recommended answers, and continue along the recommended path until fully implemented, do NOT stop to wait for my answers."
- Shapes: part 3, section 8
