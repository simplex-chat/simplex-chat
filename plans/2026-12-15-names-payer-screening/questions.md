# Questions

The principles are answered (2-decisions.md, D6 to D9). Two details are open; in each, the recommended option is first, and part 3 follows it.

```mermaid
flowchart TD
  Q5{Q5, detail: earlier Bitcoin payments} -->|A, recommended: a check of their own| Q6
  Q5 -->|B: marked for the screening of new payments| Q6
  Q6{Q6, detail: how often?}
```

## Details

### Q5. How the earlier Bitcoin payments are checked

Their payers are read as those of a new payment: the payments from BTCPay, each transaction from the node. The node has to hold the block of each paying transaction with its undo data, as the spent outputs are read from it; a node pruned past that block cannot give them. The check first reads the node's pruned height, `getblockchaininfo`. Each transaction is read by its id, which a node with a transaction index answers. The blocks are read once for the other payments together, from the newest back to the oldest of their invoices' dates, about 144 blocks a day.

- A, recommended. A check of their own, run once, apart from the ether checks. A listed payer is told to the operators' group, and each payment whose payers could not be read is told with the reason. The invoice, its badge code and its name order are left unchanged.
- B. These invoices are marked for the screening of new payments, by one update of the database, without new code:
  - `screening: true` is returned in their invoice view until they are read, and for ever when a payer is listed; a buyer who opens such a badge order in another browser waits for the check;
  - a listed badge is reported with "its badge code is not issued", though the code was issued;
  - a name order still taken is credited its price twice, so B is limited to badges;
  - they join the screening of new payments, which runs every 5 seconds and reads one invoice after another: a slow or failing read of an old payment repeats every 5 seconds, and new names and badges in screening wait behind it.

### Q6. How often

- A, recommended. New ether payments are read every 5 minutes, with the reads of the sanctions file, and all payers and every holder are checked again with each new version of the lists, every 6 hours, and at least once a day; an address is told again only when its entries change. The payment reads cover only new blocks, so the cost is close to a daily check.
- B. Once a day.
