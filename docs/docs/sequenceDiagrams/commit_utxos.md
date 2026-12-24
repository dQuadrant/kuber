---
title: Commit UTxOs
---

:::note
This is how Hydra 1 works. With Hydra 2 the head is open after the first transaction, and nobody has to commit. A commit is a deposit that the open head takes in.
:::

Each member locks their chosen UTxOs onchain by posting a commit transaction, utilizing their participation token. Finally, a collectCom transaction is posted to aggregate all committed UTxOs into the initial head state and transition the mainchain state machine to the "open" state, enabling offchain processing to commence.

![Commit UTxOs](../../static/img/commit.jpg)

