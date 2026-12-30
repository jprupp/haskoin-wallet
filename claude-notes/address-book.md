# The address book

Contacts: `newcontact`, `contacts`, `deletecontact`, a contact in `label`,
`tag`, `untag` and `show`, and a contact whose address a wallet holds. The
contacts of a transaction are in `claude-notes/transaction-view.md`.

## Which of the two an address is

- `label`, `tag`, `untag` and `show` go through `namedAddress`
  (`Commands/Contact.hs`): the wallets first, on any network, then the
  address book. Only `deletecontact`, and `label`, `tag` and `untag` with
  `--contact` (`contactNamed`), reach a contact whose address a wallet holds.
- A sentence that advises a command on an address keeps the `--network` and the
  `--type` typed (`completedCommand` in `Commands/Label.hs`, `networkOption` in
  `Commands/Contact.hs`), and names the network when the address is found on
  several (`networkWhenSeveral`): the command would work on another one.
- An address found nowhere: the advice of `newcontact` comes from
  `contactChoice` (`Commands/Contact.hs`), which `newcontact` uses too. That of
  `hw show PATH` goes by `readingNetworks`, which reads the legacy form on bch.
  `--network NETWORK` (`networkToGive`) is for a network hw cannot tell.

## A label where a payment takes an address

- `namingContactLabel` (`Commands/Payment.hs`) wraps each reading of the
  recipients of a payment or of a sweep: after a refusal, it says that a
  recipient is the label of a contact (`recipientByLabel`, `Tx/Recipient.hs`).
  A new command that pays wraps its reading too. `label`, `tag`, `untag` and
  `show` given a label keep their refusal, by a ruling.

## The form of the address of a new contact

- `newcontact` and a contact record of `importwallet` read the address with
  `payeeAddress` (`PayeeAddress.hs`): on a Bitcoin Cash network the CashAddr
  form alone, and the legacy form is refused (`legacyRefusal`). The lookups
  above read both forms (`contactsNamed`). `contacts --after` reads the
  CashAddr form alone (`claude-notes/listings.md`). `payments.md` has more.

## A contact whose address a wallet holds

- Never stored: `contactHolders` (`Database/Contact.hs`) asks the addresses
  each time, on the network of the contact, through `heldRowsOnNetwork`
  (`Database/Address.hs`), which `heldElsewhere` and `newcontact` use too.
- Three places tell the user. `contacts`: its rows are `(Contact, Maybe
  Holder)`. An address answer: `retaggedAnswer` (`Commands/Answer.hs`) reads
  `contactAt`. `sync`: `shownHeldContacts` (`Commands/Sync.hs`), at each run.
- The words are in `Cli/PrettyPrinter/Contact.hs`: `heldWords`,
  `heldContactsDoc`, `alsoContactField`.
- Left as it is, by a ruling: the tag filters of `Database/Tag.hs`
  (`atTaggedContact`, `atContactWithTag`) and `tags` still count the tags of
  such a contact, while the views of a transaction hide it (`txInfoElsewhere`).

## An address book without a wallet

- A database may hold contacts and no wallet. Three places then treat it as
  a database that holds something: `backUpLabels` (a copy unless the file
  would be empty), `portfoliosToExport` of `exportwallet`, and the backup
  before `restoredatabase` (`hasContacts`, `Database/Contact.hs`).
- Its file has no key record, so `namingUnusedTags` leaves out the tags that
  nothing has. The manual says so, under `hw exportwallet`.

## Tests

- A home whose wallet holds the address of a contact: `holdingContact` of
  `Workflow/ContactSpec.hs`. It adds the first address of the test wallet as
  a contact before `receive` gives it out: `newcontact` cannot know it then.
- `ResponseAddress`, `ResponseSync` and `ResponseContacts` are matched by
  position in `Workflow/TestUtils.hs`, `Workflow/TagSpec.hs`, `RegtestUtils.hs`,
  `Arbitrary.hs` and the printer specs: a new field is an edit of each.
- A database without a wallet, in process: `inWallet dir (return ())` of
  `CommandsSpec.hs`, or `versionedWalletIn` for `restoredatabase`. With the
  binary: `withHome`, before `newTestPortfolio`.
