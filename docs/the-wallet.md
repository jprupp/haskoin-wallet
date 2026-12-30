# The wallet

This page is part of the [manual of `hw`](README.md), under [Commands](commands.md).

## Automatic backups

`hw` backs up your wallets by itself. After each command that changes your
wallets, your labels, your [tags](tags.md) or
your [address book](address-book.md), it writes a copy into
`~/.hw/auto-backups`. It keeps the recent copies, and fewer and fewer of the
older ones. There are two kinds of copy:

- **The database**, after each command that adds a wallet or a portfolio:
  `newportfolio`, `recover` and `importwallet`. `recover` and `importwallet`
  make a copy only when they create a portfolio.
- **The labels**, after each command that changes the labels, the tags or
  the address book. A copy of the labels is the file that
  [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) writes without options. It holds every
  portfolio of every wallet, with their descriptions, the labels and the
  tags of their addresses and transactions, the coins locked with
  [`lockcoin`](coins.md#hw-lockcoin), and the address book. A database that holds
  contacts and no wallet gets these copies too: each is the address book
  alone.

```console
$ ls ~/.hw/auto-backups
portfolios-labels-2026-11-14T09-12-05.317Z-wallets-1-portfolios-2.jsonl
portfolios-labels-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.jsonl
portfolios-labels-2026-11-14T10-20-48.902Z-wallets-1-portfolios-3.jsonl
portfolios-version-5-2026-11-14T09-11-40.250Z-wallets-1-portfolios-1.sqlite
portfolios-version-5-2026-11-14T09-12-05.104Z-wallets-1-portfolios-2.sqlite
portfolios-version-5-2026-11-14T10-20-48.689Z-wallets-1-portfolios-3.sqlite
```

Each name gives the time of the copy and how many wallets and portfolios it
holds. The name of a copy of the database also gives its format version. The
time is in UTC, to the millisecond. So the names sort in the order in which
`hw` made the copies, whatever your time zone, and two commands in the same
second make two files.

`hw` makes a copy after the change, so the newest copy holds the wallet as
the last command left it. When you create your third portfolio, the copy
holds three portfolios. `hw` writes the new copy first, and then removes the
copies it no longer keeps.

Three commands remove data: `deleteportfolio`, `deletewallet` and
`restoredatabase`. `hw` makes a copy of the database and of the labels before
each of them. That copy is the last one that holds what the command removed,
and the answer of the command names its two files. It is in
`~/.hw/auto-backups` with the other copies, and `hw` keeps it by the same
rules.

These three commands make no copy after they are done. Each command makes
one backup, of what is worth the most, and here that is the data the command
removes. What the database holds afterwards is in another file already. After
a deletion, the copy made before holds everything that is left. After a
restore, the file you restored from holds everything that the database holds.
A copy made after would also take the place of the copy made before as the
last copy of its hour, which is one of the copies that `hw` keeps longest.

**Which copies are kept.** For each kind, `hw` keeps a copy when at least one
row of this table keeps it:

| Kept | Which copies |
|---|---|
| The 10 newest | Whatever their times |
| 24 by the hour | The last copy of each hour |
| 7 by the day | The last copy of each day |
| 4 by the week | The last copy of each week, which starts on Monday |
| 12 by the month | The last copy of each month |

Each row reaches back over one unit of the next row: the hourly copies cover
a day, the daily copies a week, the weekly copies a month and the monthly
copies a year. One copy often counts for several rows. So the directory holds
at most 57 copies of each kind, and usually far fewer.

The ten newest copies let you step back through your last ten changes. The
other rows keep older copies, which a plain count of ten would lose. Each
label you set makes a copy. So a script that sets twenty labels makes twenty
copies in a few seconds. If `hw` kept the ten newest copies only, that script
would push out every copy made before it ran. With the other rows, the last
copy of the hour before the script stays, and so do the copies of the days
and months before. Backup programs call this scheme grandfather-father-son.

`hw` counts the hours, days, weeks and months in which it made a copy, in
UTC, as the names give them. It does not count back from today. So a wallet
left alone for two years loses no copy, since only a newer copy pushes an
older one out. The numbers of the table are fixed, and no key of the
configuration changes them.

These commands make a copy of the labels: `newportfolio`, `recover`,
`importwallet`, `label`, `tag`, `untag`, `renametag`, `deletetag`,
`newcontact`, `deletecontact`, `receive` with `--label` or `--tag`,
`lockcoin`, `unlockcoin`, `preparetx` with `--tag-change`, `signtx`,
`signsweep`, `send`, `sendall`, `sweep`, `broadcast`, `importtx` and
`deletetx`. `hw` does not write a copy of the labels that is equal to the
newest one. So a
command that changes nothing pushes out no older copy. Nor does `hw` write a
copy that would be empty, of a database with no wallet and no contact.

A command that fails makes no copy. `hw` prints nothing when it makes a copy.
When it cannot make one, it warns on stderr, and the command itself is still
done:

```console
$ hw label portfolio "Savings"
The labels were not backed up. The file
/home/you/.hw/auto-backups/portfolios-labels-2026-11-15T17-40-02.551Z-wallets-1-portfolios-2.jsonl
could not be written: permission denied. The command itself is done. To make a
copy now, run: hw backup
```

[`showbackups`](#hw-showbackups) tells how many copies there are of each kind,
and how long ago the newest was made. Run it to check that the copies are
being made.

Before you restore a copy, give it to [`show`](addresses.md#hw-show) to see what it
holds. For a copy of the database, `show` lists the wallets and their
portfolios. For a copy of the labels, it shows what `importwallet` would do
with the file.

To restore a copy of the database, run
[`restoredatabase`](#hw-restoredatabase) with it. To restore a copy of the
labels, run [`importwallet`](wallets-and-portfolios.md#hw-importwallet) with it in a new database.
`importwallet` brings back the portfolios, their labels and their tags, and
a `sync` then brings back their history.

The copies are on by default. To turn them off, set `autobackup-database` or
`autobackup-labels` to `false` in the [configuration](configuration.md#configuration).

**Files of your own in `auto-backups`.** `hw` removes the older copies it made
there, and nothing else. It treats a file as one of its copies only when all
of these are true:

- Its whole name has the form `hw` writes. That is `portfolios-version-`,
  the version, the time and the two counts, ending in `.sqlite`. Or it is
  `portfolios-labels-`, the time and the two counts, ending in `.jsonl`.
  Every part is written as `hw` writes it, with nothing added.
- It is a regular file, not a directory or a link.
- It is not empty. A crash or a power loss can leave an empty file under
  such a name, in place of a copy that was not finished. `hw` does not count
  it among the copies it keeps, and removes it when it makes the next copy.

A copy that was not finished can also leave the file that `hw` was filling:
the name of the copy, followed by a number and `.tmp`, at times with a second
file that ends in `.tmp-journal`. Neither is a copy. `hw` removes them when it
makes the next copy of that kind.

A file under any other name stays where it is, and `hw` does not count it
among the copies it keeps. So a file you name yourself is safe there, such
as `before-the-move.sqlite`. A copy that `hw` made is safe too, once you add
a word to its name, as in
`portfolios-labels-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2-keep.jsonl`.
Still, the better place for a file you want to keep is outside this directory.
[`backup`](#hw-backup) writes the same two files to `~/.hw/user-backups`,
where `hw` removes nothing.

> **Good to know**
>
> - **`preparetx` makes no copy of the labels, unless it has
>   `--tag-change`.** Nor do `preparesendall`, `preparesweep` and `bumpfee`.
>   The file of the labels holds only the transactions that are signed. So
>   the label and the tags of a pending transaction go into a copy once
>   `signtx`, `signsweep`, `send`, `sendall` or `sweep` signs the
>   transaction.
>   `preparetx --tag-change` makes a copy because it tags a change address,
>   and the file holds every tagged address.
> - **`sync` makes no copy.** In the file of the labels, a sync changes only
>   what the chain tells: the height, the fee and the value of a transaction,
>   and the locked coins that were spent. A sync after `importwallet` brings
>   all of that back.
> - **A `send` or a `sendall` that could not send its transaction makes no
>   copy.** The transaction stays signed and pending, with its label. The
>   [`broadcast`](payments.md#hw-broadcast) or [`deletetx`](transactions.md#hw-deletetx) that you run
>   next makes the copy.
> - **A wallet you delete disappears from the copies with time.** The copy
>   made right before `deletewallet` is the last one that holds it. The
>   copies made after later changes do not hold it, and they push out the
>   older ones with time, by the table above. To keep a wallet for good, run
>   [`backup`](#hw-backup) before you delete it: `hw` never removes a file in
>   `~/.hw/user-backups`.
> - **After a deletion, the newest copy still holds what was deleted.** That
>   stays so until the next command that makes a copy. To bring back the
>   database as it is now from that copy, restore it and delete again.
> - **After a restore, the newest copy holds the database that was
>   replaced.** `hw` makes no copy of the restored database: the file you
>   restored from is that copy, so keep it. To have a copy of the restored
>   database in `~/.hw` too, run [`backup`](#hw-backup).
> - **`hw` treats a file moved in from `user-backups` as one of its copies.**
>   A copy of the database or of the labels has the same form of name in both
>   directories. Once you move it into `auto-backups`, `hw` removes it when
>   no row of the table above keeps it.
> - **The copies stay with the database.** `auto-backups` is in `~/.hw`, next
>   to the database. When `~/.hw` is a
>   [link to another disk](configuration.md#keep-hw-on-another-disk), an encrypted one for
>   instance, the copies are on that disk too.
> - **The copies show every address of every wallet**, as a file of
>   `exportwallet` does. When `hw` creates `auto-backups`, it lets only you
>   enter the directory. It makes each copy readable by you alone.

## `hw backup`

`hw backup` copies the database to a file you name, or into
`~/.hw/user-backups`. The copy holds every wallet and portfolio, with their
addresses, labels, tags, coins, transactions and pending transactions. It
holds no private key.

```console
hw backup
hw backup ~/hw-2026-10-30.sqlite
```

Without a file name, `backup` writes two files into `~/.hw/user-backups`: the
copy of the database, and a file of its labels. The file of the labels is
the one that [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) writes without options. `hw`
names the two files as it names the [automatic backups](#automatic-backups).
The name of the copy of the database starts with `portfolios-version-` and
its format version. The name of the file of the labels starts with
`portfolios-labels-`. Both names then give the time of the backup in UTC, and
how many wallets and portfolios the database holds:

```console
$ hw backup
The database was copied to /home/you/.hw/user-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-3.sqlite
Its labels were written to /home/you/.hw/user-backups/portfolios-labels-2026-11-14T10-05-33.123Z-wallets-1-portfolios-3.jsonl
```

Only an `hw` with the same database format can read the copy of the
database. The file of the labels lasts longer:
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) of any later `hw` can read it, and so can
other wallets. `hw` never removes a file in `~/.hw/user-backups`. It keeps
its own [automatic backups](#automatic-backups) apart, in
`~/.hw/auto-backups`, where it removes the older ones. When you name a file,
`backup` writes the copy of the database only, without the labels.

[`show`](addresses.md#hw-show) with a copy lists the wallets and the portfolios it holds,
and does not change the copy. Run it before you restore a backup, to see what
comes back. The first line of its answer reads `SQLite database` for a copy
of the database, and `BIP 329 file` for a file of labels. So you can tell the
two files of a backup apart:

```console
$ hw show ~/hw-2026-10-30.sqlite
SQLite database  /home/you/hw-2026-10-30.sqlite
  A database of hw at format version 5, with 1 wallet and 2 portfolios

wallet0  fingerprint bc560f95
  * portfolio0  created 21 Oct 2026  "Savings"
    portfolio1  created 28 Oct 2026
```

[`restoredatabase`](#hw-restoredatabase) replaces the database with the copy.
To restore the file of the labels, give it to
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) instead, which reads it into a database of
any version.

`hw` writes into `~/.hw/user-backups` only when you run `backup`. The copies
it makes by itself all go to `~/.hw/auto-backups`. That includes the copy it
makes before a command that removes data: before
[`deletewallet`](wallets-and-portfolios.md#hw-deletewallet) and
[`deleteportfolio`](wallets-and-portfolios.md#hw-deleteportfolio) delete, and before `restoredatabase`
replaces the database. [`showbackups`](#hw-showbackups) counts the backups of
both directories, and names the newest of each.

## `hw showbackups`

`hw showbackups` shows the backups that `hw` keeps, and changes nothing. It
runs on [a damaged database](#a-damaged-database) too. It
reads the two directories of backups:

- `~/.hw/auto-backups`, the [copies `hw` makes by itself](#automatic-backups)
  of the database and of the labels.
- `~/.hw/user-backups`, the copies [`backup`](#hw-backup) wrote.

For each kind of automatic copy, the database and the labels, and for the
user backups, it gives the number of copies, how long ago `hw` made the newest
one, and the name of that one:

```console
$ hw showbackups
Automatic backups  /home/you/.hw/auto-backups
  Database: 3 copies, the newest made 2 days ago
            portfolios-version-5-2026-11-12T09-11-40.250Z-wallets-1-portfolios-3.sqlite
  Labels  : 12 copies, the newest made 5 minutes ago
            portfolios-labels-2026-11-14T10-20-48.902Z-wallets-1-portfolios-3.jsonl

User backups  /home/you/.hw/user-backups
  Database: 1 copy, made 21 days ago
            portfolios-version-5-2026-10-24T08-00-00.000Z-wallets-1-portfolios-2.sqlite
```

Run it to check that `hw` makes its copies. `hw` prints nothing when it makes
a copy. When it cannot make one, it warns on stderr, and a script may never
show you that warning. When the newest copy is older than your last change,
`hw` missed a copy. Run [`backup`](#hw-backup) to make one now. A deletion
and a restore are the exception: `hw` makes their copy right before them, and
none after.

Give one of these files to [`show`](addresses.md#hw-show) to list the wallets and the
portfolios of a copy, or to [`restoredatabase`](#hw-restoredatabase) to
restore it.

With `--json`, the answer gives the same under the keys `automatic` and
`user`. Each kind has its count under `copies`, and the file and the time of
the newest copy under `newest`, which is `null` when there is none. The two
automatic kinds also say whether they are on, under `enabled`.

> **Good to know**
>
> - **The answer says when a kind is turned off.** With `autobackup-database`
>   or `autobackup-labels` set to `false`, that kind has one more line, which
>   starts with `Turned off`. The line comes below the copies that `hw` made
>   while the kind was on.
> - **`showbackups` counts only the copies of `hw`.** It leaves out a file of
>   your own in one of the directories. `hw` never removes such a file
>   either.
> - **A user backup counts once.** Each has two files, the copy of the
>   database and the file of its labels. `showbackups` counts the copies of
>   the database.
> - **A directory that is not there is not taken for an empty one.** When a
>   directory of backups is a link to a directory that does not exist, as on
>   a drive that is not mounted, its copies are out of reach, not missing.
>   `showbackups` then fails and says so, in place of `no copy yet`:
>
>   ```console
>   $ hw showbackups
>   Error: The directory /home/you/.hw/auto-backups links to
>   /media/you/vault/backups, which does not exist. If it is on a drive, mount the
>   drive and try again.
>   ```
>
>   It fails too when a file stands where the directory goes, since `hw` can
>   write no copy there.

## `hw restoredatabase`

`hw restoredatabase FILE` replaces the database with a copy of it. The copy
is a file that [`backup`](#hw-backup) wrote, or a `.sqlite` file of
`~/.hw/auto-backups` or `~/.hw/user-backups`.
[`showbackups`](#hw-showbackups) names the newest copy in each directory.
Before you restore a copy, [`show`](addresses.md#hw-show) lists the wallets and the
portfolios it holds.

```console
hw show ~/hw-2026-10-30.sqlite              # what the copy holds
hw restoredatabase ~/hw-2026-10-30.sqlite
hw sync                                     # bring its history up to date
```

`restoredatabase` replaces the whole database. Everything the copy holds
comes back: the wallets, their portfolios, the addresses, the labels, the
tags, the address book, the coins, the transactions, the pending
transactions and the active portfolio. Everything that the database holds and the copy does not is lost,
such as a wallet you created after you made the copy. So `restoredatabase`
asks first, and says what the database and the copy hold:

```console
$ hw restoredatabase ~/hw-2026-10-30.sqlite
The database holds 1 wallet and 3 portfolios. The copy holds 1 wallet and 2
portfolios, and replaces all of it. hw copies the database into auto-backups
first. Replace the database? [y/N] y
The database was restored from /home/you/hw-2026-10-30.sqlite

wallet0  fingerprint bc560f95
  * portfolio0  created 21 Oct 2026  "Savings"
    portfolio1  created 28 Oct 2026

The database it replaced was copied to /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-3.sqlite
Its labels are in /home/you/.hw/auto-backups/portfolios-labels-2026-11-14T10-05-33.123Z-wallets-1-portfolios-3.jsonl

Next, sync the wallet, to bring the history of the copy up to date:
  hw sync
```

Before it replaces the database, `hw` copies it and its labels into
`~/.hw/auto-backups`, with its other [automatic backups](#automatic-backups).
So if you restore the wrong copy, run `restoredatabase` with that backup to
undo it. `hw` keeps that backup by the rules for the automatic backups, so
newer copies push it out with time.

`hw` makes no copy after the restore. The file you restored from holds
everything that the database holds now, so keep that file. The backup made
before the restore stays the newest copy in `~/.hw/auto-backups` until the
next command that makes one.

`--yes` answers the question in advance, for [scripts](scripts.md#scripts). A database
without a wallet and without a contact has nothing to lose, so `hw` asks
nothing and makes no backup of it. That is the case when you restore on a new
computer. `hw` then makes no copy at all, and `~/.hw/auto-backups` stays
empty until the next command that makes a copy. To have a copy on the new
computer at once, run [`backup`](#hw-backup) after the restore.

A database that holds contacts and no wallet has its
[address book](address-book.md) to lose, which the restore replaces with
that of the copy. `hw` asks nothing there either, and backs up the database
and its labels first, as above. The answer names the two files, and
[`importwallet`](wallets-and-portfolios.md#hw-importwallet) with the file of the labels brings the
contacts back.

The copy holds the history as its last sync left it, so run
[`sync`](wallets-and-portfolios.md#hw-sync) afterwards. The settings in `~/.hw/config.toml` are not
part of the database, and stay as they are.

`restoredatabase` also replaces a database that SQLite cannot read. It asks
nothing then, and moves the damaged file into `~/.hw/broken-databases` in
place of a backup, once the new database is whole.
[A damaged database](#a-damaged-database) shows it.

**Why a command, and not a file put in place.** You could restore a copy by
hand, by putting it in place of `~/.hw/portfolios.sqlite`. That has two
risks. First, a command that was cut short, by a crash for instance, leaves a
file `portfolios.sqlite-wal` beside the database. That file holds changes
that belong to the old database, and SQLite would apply them to the new file.
Second, another `hw` command may be running, and may still write to the old
file. `restoredatabase` avoids both. It writes the rows of the copy into the
database through SQLite, in one transaction, under the
[lock](command-line.md#one-command-at-a-time) of every command that changes the
wallet. A restore that fails half way leaves the database as it was. The one
exception is a fault of the disk during the restore over a
[damaged database](#a-damaged-database), which can leave files for you to
move back.

> **Good to know**
>
> - **`hw` restores only a copy of its own database format.** The copy must
>   have the format version of this `hw`, which `hw --version` shows. `hw`
>   refuses a copy of the database of an earlier version, and one of a newer
>   `hw`. [Upgrading from an earlier version](upgrading.md#upgrading-from-an-earlier-version)
>   tells how to create the wallet again instead.
> - **The file of the labels is not a database.** A backup has two files with
>   the same time in their names. `restoredatabase` takes the `.sqlite` one,
>   and refuses the `.jsonl` one. Give that one to
>   [`importwallet`](wallets-and-portfolios.md#hw-importwallet).
> - **What the copy holds stays as it is.** `hw` writes nothing to a copy that
>   it made, so two restores can read one copy at the same time. The one
>   exception is a copy of the live database that you made by hand, with its
>   file `-wal` beside it. That file holds the last changes. SQLite moves
>   them into the copy as it reads it, and removes the file.
> - **Another program may hold one of the two files.** The restore then stops
>   with `Another program holds the database /home/you/.hw/portfolios.sqlite or
>   the copy copy.sqlite, which may be an hw command that uses the same copy.
>   Nothing was restored, and the database is as it was`. Run it again once
>   that program has ended.
> - **Restore only a copy you trust.** A copy that was out of your hands, on
>   a USB key or in a shared or cloud folder, may carry the account keys of
>   someone else under the fingerprint of your wallet. Neither `show` nor
>   `restoredatabase` can tell: without the mnemonic, `hw` cannot prove that
>   an account key belongs to the fingerprint. `receive` would then give out
>   their addresses. Before you give out an address of a restored account,
>   check one address of each account on the signer, as
>   [Check an address before you give it out](quick-start.md#check-an-address-before-you-give-it-out)
>   explains. On the signer, run `hw show TYPE/0/0 --network NETWORK`, with a
>   path such as `bip84/0/0`. It must show the same two ends as the first
>   address that `receive` gives here on that network and type.
> - **With `autobackup-database` set to `false`, `hw` keeps no backup of the
>   database it replaces.** The question says so. Run [`backup`](#hw-backup)
>   first.
> - **`hw` cannot restore into a database of another version.** When every
>   command refuses the database in `~/.hw` for its format version, move
>   `portfolios.sqlite` aside first, with the files `portfolios.sqlite-wal`
>   and `portfolios.sqlite-shm` if they are there. `hw` then starts a new
>   database, and `restoredatabase` fills it. A
>   [damaged database](#a-damaged-database) is another matter: `hw` moves
>   that one itself.
> - **The newest copy of the labels may be newer than the copy of the
>   database.** `hw` copies the database only when a command adds a wallet or
>   a portfolio, or is about to remove one, and the labels after each change
>   to them. After the restore, run [`importwallet`](wallets-and-portfolios.md#hw-importwallet) with
>   the newest copy of the labels to bring the newer labels in. The restore
>   itself makes no copy of the labels after it, so the newest one is still
>   the one from before the restore. `importwallet` gives a label only to
>   what has none: it ends its answer with each label of the copy that it did
>   not take, beside the label that stays. Set those you want with
>   [`label`](addresses.md#hw-label).

## A damaged database

A copy of `~/.hw/portfolios.sqlite` that stopped halfway, a full disk or a
file put there by mistake can leave a file that SQLite cannot read. `hw`
then tells you so, and how to get your wallet back. Every command but three
stops with the same answer, and changes nothing:

```console
$ hw portfolios
The database /home/you/.hw/portfolios.sqlite is damaged: SQLite cannot read it
(database disk image is malformed). To put the newest backup in its place, run:

  hw restoredatabase /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.sqlite

restoredatabase moves the damaged database into the directory
/home/you/.hw/broken-databases. hw showbackups shows the other backups.
```

The words between the parentheses are those of SQLite. The backup that `hw`
names is the newest copy of the database in `~/.hw/auto-backups` and
`~/.hw/user-backups`, by the time in its name. Three commands still run on a
damaged database: [`showbackups`](#hw-showbackups), to see the other backups,
[`show`](addresses.md#hw-show) of a database file, to see what a backup holds
before you restore it, and [`restoredatabase`](#hw-restoredatabase), to put
one in place:

```console
$ hw restoredatabase ~/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.sqlite
The database was restored from /home/you/.hw/auto-backups/portfolios-version-5-2026-11-14T10-05-33.123Z-wallets-1-portfolios-2.sqlite

wallet0  fingerprint bc560f95
  * portfolio0  created 21 Oct 2026  "Savings"
    portfolio1  created 28 Oct 2026

The damaged database it replaced was moved to /home/you/.hw/broken-databases/portfolios-2026-11-16T08-12-45.310Z.sqlite

Next, sync the wallet, to bring the history of the copy up to date:
  hw sync
```

`restoredatabase` asks nothing here, and makes no backup first: `hw` cannot
read what the damaged database holds. It moves the file instead, and deletes
nothing. It builds the new database beside the damaged one first, in a new
file of its own, and moves the damaged file only when the new one is whole. So
a restore that fails before that move, as with a copy that `hw` cannot read,
leaves the damaged database where it was, and you can try another copy. The
move itself seldom fails. When it does, `hw` puts back each file that it
moved: nothing was restored, and the damaged database is where it was. When
`hw` cannot put a file back either, its answer names that file and the place
it belongs at. The place was free when `hw` stopped. Keep it free: stop every
other `hw` command first, and a program that runs `hw`, as a desktop
application does. A command that finds no database starts a new one there.
Then look at every place that the answer names, before you move a file. When
all of them are free, move the files back one at a time, in the order of the
answer. Use `mv -n`, which moves a file only where none is. If a file did not
move, move no other file after it. When one of the places is taken, move none
of the files, and leave them in `broken-databases`: a log of the damaged
database (`-wal`) must never go beside another database. In each case, then
run `restoredatabase` again. It restores the copy, also into a new database
that it finds.

Three steps bring the wallet back as it was:

```console
hw restoredatabase FILE     # the newest copy of the database
hw sync                     # its history, up to date
hw importwallet FILE        # the newest copy of the labels in ~/.hw/auto-backups
```

The last step matters when you changed a label, a tag or a contact after the
copy of the database was made. `hw` copies the database when a command adds a
wallet or a portfolio, and the labels after each change to them. So the
newest copy of the labels is often the newer one. `importwallet` gives a
label only to what has none, and ends its answer with each label of the copy
that it did not take: a label that you changed after the copy of the database
was made. Set those with [`label`](addresses.md#hw-label).

**The directory `broken-databases`.** The damaged database goes to
`~/.hw/broken-databases`, under the name of the database and the time of the
move, as in `portfolios-2026-11-16T08-12-45.310Z.sqlite`. The files that
SQLite keeps beside a database, `portfolios.sqlite-wal` and
`portfolios.sqlite-shm`, go with it under the same name. `hw` never reads the
directory again and never removes a file there. Delete the files once your
wallet is back. When `~/.hw/portfolios.sqlite` is a
[link to a file elsewhere](configuration.md#keep-hw-on-another-disk),
`broken-databases` is next to that file, on the same disk, and the link stays.

**The file of the new database.** `hw` builds the new database in
`portfolios.sqlite`, followed by a number and `.tmp`, beside the database.
The file takes the name of the database at the end, and `hw` removes it when
the restore fails. A restore that is killed can leave it, at times with files
that end in `.tmp-wal` and `.tmp-shm`: delete them when you find them. `hw`
never writes over or removes another file there, whatever its name.

**Why `hw` does not move the file at once.** `hw` could move a damaged
database aside as soon as it sees one, and start a new database. The next
command would then show a wallet without a portfolio, with no word of why. So
`hw` changes nothing until you run `restoredatabase`, and repeats its answer
until then. `restoredatabase` is also safer than a move by hand: a
`portfolios.sqlite-wal` left behind holds changes of the old database, and
SQLite would apply them to the new one.

**Without a backup of the database.** When `hw` has no copy of the database
in its two directories, its answer says so. It takes a backup you keep
elsewhere with `restoredatabase FILE`. Without one, it gives the commands that
move the database aside and create the wallet again, in two ways:

```console
$ hw portfolios
The database /home/you/.hw/portfolios.sqlite is damaged: SQLite cannot read it
(file is not a database). hw has no backup of it in the directories
/home/you/.hw/auto-backups and /home/you/.hw/user-backups.

With a backup kept elsewhere, run hw restoredatabase FILE, which moves the
damaged database into the directory /home/you/.hw/broken-databases.

Without one, move the damaged database aside and create the wallet again:

  mv /home/you/.hw/portfolios.sqlite /home/you/.hw/portfolios-old.sqlite

Then, from the newest copy of its labels, which brings back the portfolios,
their labels and their tags:

  hw importwallet /home/you/.hw/auto-backups/portfolios-labels-2026-11-15T17-40-02.551Z-wallets-1-portfolios-2.jsonl
  hw sync
  hw importwallet /home/you/.hw/auto-backups/portfolios-labels-2026-11-15T17-40-02.551Z-wallets-1-portfolios-2.jsonl

The second importwallet sets the labels of what the sync found. Or, from the
mnemonic, which brings back the portfolios that were paid, without their labels:

  hw recover
```

The first way needs no mnemonic. [`importwallet`](wallets-and-portfolios.md#hw-importwallet) runs
twice because a label of a transaction or of an address that the new database
does not have yet waits for the [`sync`](wallets-and-portfolios.md#hw-sync) to find it. The second way
is [`recover`](wallets-and-portfolios.md#hw-recover). When `hw` has no copy of the labels either, it
gives the second way only. A database that another build of `hw` made, with
other tables, gets the same two ways: no backup of the database helps there,
since that build made the backups too.

> **Good to know**
>
> - **`hw` tells a damaged database by what SQLite says, and checks nothing
>   more.** A file that SQLite reads is taken as sound.
> - **Other failures of the database get a sentence too.** A full disk stops
>   the command with the words of SQLite, as in `SQLite could not use the
>   database /home/you/.hw/portfolios.sqlite (database or disk is full)`.
>   Nothing is moved then.
> - **`hw` must be able to write `~/.hw`, even for a command that only
>   reads.** SQLite keeps the journal of the database there, beside it. A
>   directory you may not write, such as one on a disk mounted read-only,
>   stops every command with `The folder /home/you/.hw cannot be written`.
>   A database file you may not write stops it with `The database
>   /home/you/.hw/portfolios.sqlite cannot be written`. Each sentence says
>   what to give the right to write to.

## `hw exportsheet`

`hw exportsheet FILE` writes the whole wallet to a new spreadsheet. Each of
the six listings has a tab: the portfolios, the addresses, the balances, the
coins, the transactions and the pending transactions. A last tab,
`Address book`, holds the contacts of the
[address book](address-book.md), in the columns of `contacts --csv`. The
file is an OpenDocument spreadsheet (`.ods`), the format of LibreOffice,
which Excel and Google Sheets open too. Each tab holds every row of its
listing, in the same columns and the same order as its
[CSV file](listings.md#listings). So rows copied from a CSV file fit under the headings
of its tab, and the other way round.

Two more tabs hold the addresses of the transactions. `Transaction addresses`
comes after the transactions, and `Pending transaction addresses` after the
pending ones. In the tab of the transactions, the row of a transaction names
three addresses at most, and counts the others. These two tabs have a row
for every address that [`show`](addresses.md#hw-show) lists for a transaction, however
many there are. An address that several outputs pay has a row for each
output, with what that output pays. So you can filter on an address, sum by
label or by [tag](tags.md), or find every payment
to one address, even when the transaction paid more to another address.

| Column | What it holds |
|---|---|
| `Wallet`, `Portfolio`, `Network` | Where the transaction is |
| `Type` | The type of the account that holds the address, empty for an address of another wallet |
| `Txid`, `Short txid` | The transaction. They match the row with the row of the transaction in the tab of the transactions. A pending transaction has its nosigHash first |
| `Time`, `Direction`, `Status` | Those of the transaction, repeated on each of its rows. A pending transaction has no time here. Its row ends with the time it was created |
| `Role` | `from` for an address that the transaction spends from, `to` for one it pays, and `change` for its change address, as [`show`](addresses.md#hw-show) lists them |
| `Value (sats)` | What the transaction spends from the address or pays it |
| `Address`, `Path`, `Chain`, `Address label`, `Address tags` | The address in full. Then its path, with the type of its account, such as `bip84/0/2`, its chain, its label and its tags, when the wallet holds the address |
| `Held by wallet`, `Held by portfolio` | The portfolio that holds the address, empty for an address of another wallet |
| `Contact label`, `Contact tags` | The label and the tags of the contact, when the address is in the [address book](address-book.md). Filter on a label to find every payment to or from that contact. Its rows `to` give what each payment paid it |
| `Transaction label`, `Transaction tags` | The label and the tags of the transaction, repeated on each of its rows |

Under each role, a contact of the address book comes first, then the address
with the largest value. The first is the address that the row of the
transaction names, in the tab of the transactions. Only the spreadsheet has these rows: no `--csv` option writes
them to a file.

In every tab, the tags of a row share one cell, with a space between them. A
column for each tag would not work, since the columns of a tab would then
change with the tags of the wallet. To find the rows that have a tag, filter
the spreadsheet on a word in that cell. Without `--tag` or `--untagged`, the
tabs hold every row, whatever its tags.

The tabs hold every portfolio of every wallet, whichever one is active, on the
[networks `hw` shows](wallets-and-portfolios.md#shown-and-hidden-networks). A hidden network has no row
in any tab. Each row starts with the columns that say where it belongs: its
wallet, its portfolio, its network and its type. So you can sort and sum one
tab across every wallet. In the tab of the portfolios, the column `Active`
says which portfolio is active. The receiving addresses and the change
addresses share a tab, the receiving ones first, and the column `Chain` tells
them apart.

Each cell has a type, unlike in a CSV file. A label is text, whatever it
starts with, and keeps its leading zeros. An amount is a number of satoshis,
shown with thousands separators. A time is a date and time. Each time has
three columns: the time in UTC, the time on the clock of the computer, and
how far that clock was from UTC. The header of each tab stays at the top as
its rows scroll. `hw` reads all the listings at one moment, so the tabs
agree with each other.

```console
hw exportsheet wallet.ods
```

**The rows of a tag.** With `--tag` or `--untagged`, each tab holds only the
rows that its listing shows with the same option. The spreadsheet then holds
one group of your [tags](tags.md), and not the
whole wallet:

```console
hw exportsheet business.ods --tag business    # all that has the tag business
hw exportsheet unsorted.ods --untagged        # all that has no tag
```

| Tab | With `--tag TAG`, it holds | With `--untagged`, it holds |
|---|---|---|
| `Addresses`, `Balances`, `Coins` | The addresses that have the tag, what they hold and their coins | The addresses that have no tag, what they hold and their coins |
| `Transactions`, `Pending transactions`, and the tabs of their addresses | The transactions that have the tag | The transactions left to sort, as [`txs --untagged`](transactions.md#hw-txs) lists them |
| `Address book` | The contacts that have the tag | The contacts that have no tag |
| `Portfolios` | Every portfolio | Every portfolio |

You can give `--tag` several times. A tab then holds the rows that have any
one of the tags. With `--untagged` too, it also holds the rows that have no
tag. `exportsheet` has no `--address-tag`. To find the transactions by the
tags of their addresses, filter the spreadsheet on the column `From tags`,
`To tags` or `Change tags`. For the tags of their contacts, filter it on
`From contact tags` or `To contact tags`.

**A sync may be needed first.** `hw` refuses the spreadsheet in the cases in
which it [refuses the journal](#hw-exportjournal), with `the spreadsheet` in
place of `the journal`, and writes no file. Run
[`sync`](wallets-and-portfolios.md#hw-sync) without options, then
`exportsheet` again. The options for tags change nothing of this. A CSV file
is not refused: it holds what its listing shows.

> **Good to know**
>
> - **Amounts of Bitcoin and of Bitcoin Cash share a column** when the wallet
>   holds both. The Network column tells them apart: filter on it before you
>   sum.
> - **Filter the dead transactions out before you sum the addresses.** A dead
>   transaction is one that was replaced or dropped. The tab
>   `Transaction addresses` still holds its rows, as the tab of the
>   transactions still holds the transaction. Their column `Status` reads
>   `dead`.
> - **A payment between two of your portfolios is in the tab twice.** It is a
>   transaction of each portfolio, so each lists its addresses. The first
>   columns say which portfolio a row belongs to, and `Held by portfolio`
>   says which portfolio holds the address.
> - **A payment you received lists your own addresses under `to`.** The other
>   addresses that the payer paid, the payer's change among them, do not
>   concern your portfolio and have no row. An address that the payer spent
>   from has a row without a value. A pending transaction is not sent yet,
>   so it has a row for every address, each with its value, as
>   [`show`](addresses.md#hw-show) prints it.
> - **A spreadsheet of a tag does not say that it leaves rows out.** A tab
>   has headings and rows, and no room for a note. Name the file after what
>   it holds, such as `business.ods`.
> - **An input or an output without an address has no row.** For instance, an
>   output that only writes a note in the chain pays no address.
> - **The spreadsheet tells your history.** `hw` makes it readable by you
>   alone. A spreadsheet program may still keep copies, such as backups and
>   recent files.

## `hw exportjournal`

`hw exportjournal FILE` writes the transactions of the wallet to a new
journal for [ledger], the command-line accounting program. A journal is a
plain text file that lists each transaction as an accounting entry: which
accounts the money came from, and which accounts it went to. ledger reads
the file and makes reports from it, such as what each account holds and what
you spent. The journal follows the rules of double-entry accounting.

`hw` knows what happened on the chain: what each portfolio received and paid,
the fee of each payment, and which payments went from one of your portfolios
to another. It does not know what a coin was worth on that day. It knows
what the money was for only when one of your tags says so, as **Tags as
categories** explains below. An accounting program keeps the rest. So the
journal goes one way: `hw` writes it, and you include it in a journal of
your own, where you keep your prices and your reports.

```console
$ hw exportjournal hw.ledger
Written to hw.ledger
```

Each transaction is one entry. An entry has a line for each account it
changes, called a posting, and its postings add up to zero. In this example,
a salary comes in, a rent goes to a contact of the
[address book](address-book.md), and a payment moves money from
`portfolio0` to `portfolio1`:

```
2023-11-14 * (a16ab47f) Salary of November
    ; txid: a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e
    ; time: 2023-11-14 22:13:20 UTC
    ; block: 800000
    Assets:hw:wallet0:portfolio0   0.00050000 BTC
    Income:Unknown                -0.00050000 BTC

2023-11-14 * (ab6c4eff) Landlord
    ; txid: ab6c4eff375442b68eab368ceeed561b04b7d6e309564b8cf95cd584565f7388
    ; time: 2023-11-14 22:13:20 UTC
    ; block: 800003
    ; :rent:
    Expenses:Unknown               0.00010000 BTC
    ; address: 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
    ; contact: Landlord
    Expenses:Fees:Mining           0.00002260 BTC
    Assets:hw:wallet0:portfolio0  -0.00012260 BTC

2023-11-14 ! (60d5fa22) Transfer between portfolios
    ; txid: 60d5fa22cea9fbcd0e78c8fca744b004e55c29a13e58306ca0fb7f0878f9b69d
    ; time: 2023-11-14 22:13:20 UTC
    Assets:hw:wallet0:portfolio1   0.00020000 BTC
    Expenses:Fees:Mining           0.00002260 BTC
    Assets:hw:wallet0:portfolio0  -0.00022260 BTC

2023-11-14 * Balances of hw
    Assets:hw:wallet0:portfolio0   0.00000000 BTC = 0.00015480 BTC
    Assets:hw:wallet0:portfolio1   0.00000000 BTC = 0.00020000 BTC
```

**The accounts.** A portfolio is an account. The other accounts say where its
money came from and where it went.

| Account | What is posted to it |
|---|---|
| `Assets:hw:wallet0:portfolio0` | What the portfolio gains or loses, fee included. The name is made of the indexes of the wallet and of the portfolio, which never change, so the account keeps its name |
| `Income:Unknown` | What comes from others, when no tag says where from. `hw` cannot tell a salary from a refund. The contact it came from is below the posting, with its address and its label. When it came from several contacts, that is the one that put in the most: ledger keeps one contact of a posting. The other addresses it came from are left out: they are the coins of the sender |
| `Expenses:Unknown` | What goes to others, when no tag says what it is for. Each address paid has a posting. The address is below the posting, with the label of its contact when the address book has it |
| `Expenses:Fees:Mining` | The fee of a transaction the wallet made |
| An account of yours, such as `Expenses:Housing:Rent` | What a payment with a tag pays or receives, once you give the tag that account |

The network is not a part of the account. It is the commodity of the amounts,
which is the word of ledger for a currency. The commodity is the name of the
network in capitals, such as `BTC` and `BCH`. So one account holds the coins
of a portfolio on every network, as the portfolio does in `hw`, and ledger
never adds the coins of a test network to those of Bitcoin. ledger asks for
double quotes around a commodity with a digit, so the coins of `btctest4`
are written `"BTCTEST4"`.

**The journal covers every portfolio of every wallet**, whichever portfolio
is active. A payment from one of your portfolios to another is one entry,
which moves the money between their two accounts. Its fee is the only
expense. A journal of one portfolio alone would count that money as spent.

**Tags as categories.** `hw` cannot tell a rent from a gift, but you can. Put
a [tag](tags.md) on the payment, and give the tag
an account. The table `journal-accounts` of the
[configuration file](configuration.md#the-configuration-file) gives accounts to tags, with a
line for each tag:

```toml
[journal-accounts]
rent = "Expenses:Housing:Rent"
salary = "Income:Salary"
```

`hw` then posts a payment that has the tag `rent` to `Expenses:Housing:Rent`,
and no longer to `Expenses:Unknown`. `hw send ADDRESS:0.01 --tag rent` tags
the payment as you make it, and `hw tag TXID rent` tags it afterwards. `hw`
posts a payment to a contact that has the tag `rent` to the same account. So
tag the landlord once, and `hw` files every rent. A payment that comes from a
contact works the same way: tag your employer `salary`, and `hw` files every
salary. [`hw txs --untagged`](transactions.md#hw-txs) lists the transactions that no tag
sorts yet, so you see what is left to tag. With this table, and the salary
tagged `salary`, the first two entries of the example become:

```
2023-11-14 * (a16ab47f) Salary of November
    ; txid: a16ab47fec4dadea83515835516e9240df6507475dd0f0c8cd4eba835cfd080e
    ; time: 2023-11-14 22:13:20 UTC
    ; block: 800000
    ; :salary:
    Assets:hw:wallet0:portfolio0   0.00050000 BTC
    Income:Salary                 -0.00050000 BTC

2023-11-14 * (ab6c4eff) Landlord
    ; txid: ab6c4eff375442b68eab368ceeed561b04b7d6e309564b8cf95cd584565f7388
    ; time: 2023-11-14 22:13:20 UTC
    ; block: 800003
    ; :rent:
    Expenses:Housing:Rent          0.00010000 BTC
    ; address: 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
    ; contact: Landlord
    Expenses:Fees:Mining           0.00002260 BTC
    Assets:hw:wallet0:portfolio0  -0.00012260 BTC
```

| What has the tag | What the tag files under its account |
|---|---|
| The transaction | All that the transaction pays to others, or receives from them |
| The contact of an address that the transaction pays | What the transaction pays to that address, when no tag of the transaction has an account |
| A contact that a payment you received came from | All that the payment brings, when no tag of the transaction has an account |

The tags of the transaction come before the tags of a contact. A tag on a
transaction is about that one payment. A tag on a contact is about every
payment to the contact or from it. So when you tag the deposit you paid to
the landlord `deposit`, `hw` does not file it as a rent.

The journal names the tags and their accounts in its first comment, so that
its reader knows why a payment is where it is:

```
; The transactions of every portfolio of hw on the chain, as a journal for ledger.
; hw writes this file whole each time. Do not edit it: your changes would be lost.
;
; Tags that stand for an account, from the configuration of hw:
;   rent    Expenses:Housing:Rent
;   salary  Income:Salary
```

An account is made of names with a colon between them. A name is made of
letters, digits, single spaces and the signs `- _ & ' . / +`, and the account
starts with a letter. `hw` runs no command while the table has an account of
another form, or a word that cannot be a tag. Its message says which line to
change:

```console
$ hw exportjournal hw.ledger
The configuration file /home/you/.hw/config.toml could not be read, at line 9:
the tag "rent" of "journal-accounts" has "Expenses::Rent", which is no account
of a journal: a name is missing before or after a colon
```

**An entry.** Its first line gives a date, a state, a code and a name. Its
notes and its tags are on the lines below.

| Part | What it holds |
|---|---|
| The date | The day of the transaction on the clock of the computer. The note `time` gives the time in UTC |
| The state | `*` for a confirmed transaction, which ledger calls cleared, and `!` for an unconfirmed one, which it calls pending |
| The code | The [short id](command-line.md#short-ids) of the transaction, which finds it in `hw`, as in `hw show ab6c4eff` |
| The name | The label of the transaction. When it has none, the label of the contact that the payment pays, or of the contact that a payment received came from. When there is none either, the label of the address that received the payment. Otherwise `Payment received`, `Payment sent`, `Internal transfer` or `Transfer between portfolios` |
| The notes | `txid`, the id in full, `time`, and `block`, the height of the block of a confirmed transaction |
| The tags | The [tags](tags.md) of the transaction, between colons, as ledger writes tags |

**What the journal leaves out.** A dead transaction, one that was replaced or
dropped, has no entry, since its money never moved. A
[pending transaction](transactions.md#hw-pendingtxs) has none either, since it is not on the
chain yet. The journal leaves out the
[hidden networks](wallets-and-portfolios.md#shown-and-hidden-networks), as `txs` does.

**The order.** The entries of one network come together, in the order of the
chain, the oldest first. The entries of the next network follow them.

**The balances.** The last entry states what each portfolio holds on each
network, as [`txs`](transactions.md#hw-txs) shows it beside the newest transaction. It moves
no money, and has the date of the newest entry. ledger adds up the entries of
the file, and refuses the file when a sum differs from the balance stated. So
ledger refuses a file in which the amounts of a portfolio no longer add up to
its balance. It does not see a file that lost its end, since the balances went
with it: check that the file ends with the entry `Balances of hw`.

**The transactions of a tag.** With `--tag`, `--address-tag` or `--untagged`,
the journal holds only some of the transactions: those that
[`txs`](transactions.md#hw-txs) lists with the same options. Use them for the journal you
hand to the accountant of a business, who must not see the rest:

```console
hw exportjournal business.ledger --tag business        # the transactions tagged business
hw exportjournal faucets.ledger --address-tag faucet   # those at an address or a contact tagged faucet
hw exportjournal unsorted.ledger --untagged            # those left to sort
```

The journal holds these transactions from every portfolio. A payment between
two of your portfolios keeps its whole entry when the options select either
side of it, so the entry still adds up. The first comment of the file says
which transactions it holds:

```
; The transactions of every portfolio of hw on the chain, as a journal for ledger.
; hw writes this file whole each time. Do not edit it: your changes would be lost.
;
; Only the transactions tagged business are in this file.
; It states no balances at its end: the transactions left out moved money too.
```

Such a journal has no entry `Balances of hw`. The transactions it leaves out
moved money too, so its entries do not add up to what the portfolios hold, and
ledger would refuse the file. The journal that `hw`
[keeps up to date](#a-journal-kept-up-to-date) always holds every
transaction.

**A sync may be needed first.** The reader of a journal, such as your
accountant, cannot see that a transaction is missing from it. So `hw` refuses
the journal when it could miss transactions, or hold one that the chain no
longer has, and writes no file. The rules are those of a statement for now, as
**The last sync** explains under [`report`](#hw-report). They look at every
portfolio on every network that `hw` shows, also with `--tag`,
`--address-tag` or `--untagged`:

- The last sync of a portfolio stopped under a block that has a transaction of
  another portfolio.
- The last sync of a portfolio reached a block that the chain replaced since.
- A portfolio has an address on a network and never synced there, while another
  portfolio did.
- A transaction, confirmed or not, has an address of a portfolio, and the last
  sync of that portfolio did not count the address as its own. The portfolio
  gave out the address after that sync, or the server failed in the middle of
  the sync. The journal would then show a payment between your portfolios as
  money that left the wallet.

```console
$ hw exportjournal hw.ledger
Error: The last sync of portfolio1 on btc stopped at block 800000, and the
journal counts a transaction of block 800001: it could miss transactions. Run hw
sync first
```

Run [`sync`](wallets-and-portfolios.md#hw-sync) without options, which brings
every portfolio up to date, then `exportjournal` again. A portfolio that is
only behind another, with no transaction above its block, does not hold the
journal back. Neither does a network that no portfolio ever synced with, as on
an offline computer.

**The same history gives the same file**, byte for byte. The file does not
say when it was written. So a journal you keep under version control changes
when your history or the table `journal-accounts` changes, and at no other
time.

**The declarations.** After its first comment, the file declares the
commodities, the accounts, and the names of the notes and of the tags it
uses. ledger asks for these declarations when you run it with its strict
checks, such as `--pedantic`. The file passes those checks as it is.

**Reports.** These commands of ledger run on the file as `hw` wrote it:

```console
ledger -f hw.ledger balance                     # what each portfolio holds, what came in and what went out
ledger -f hw.ledger register Assets:hw          # every movement of the portfolios, with a running total
ledger -f hw.ledger --cleared balance Assets    # what the portfolios hold, confirmed transactions only
ledger -f hw.ledger register Expenses:Fees      # the fees paid, one by one, and their total
ledger -f hw.ledger balance Expenses:Housing    # what your tags filed under Expenses:Housing
ledger -f hw.ledger register %rent              # the transactions tagged rent
ledger -f hw.ledger register @Landlord          # the entries named Landlord
ledger -f hw.ledger print code ab6c4eff         # one transaction, by its short id
ledger -f hw.ledger --pedantic balance          # the same balance, with the strict checks of ledger
```

**In a journal of your own.** Include the file, and add what `hw` does not
know. An `alias` gives the account of a portfolio a name of your own. A `P`
line gives a price, and the option `-X` of ledger values a report at that
price. An entry of your own says what an unknown posting was: the entry
below moves the salary out of `Income:Unknown`. A tag with an account does
the same for every payment that has the tag, and you write no entry.

```
alias Assets:hw:wallet0:portfolio0=Assets:Bitcoin:Spending
alias Assets:hw:wallet0:portfolio1=Assets:Bitcoin:Savings

commodity EUR
    format 1000.00 EUR

P 2023-11-14 BTC 33000.00 EUR

include hw.ledger

2023-11-14 * Salary of November
    Income:Unknown   0.00050000 BTC
    Income:Salary   -0.00050000 BTC
```

```console
ledger -f my.ledger balance Assets              # the portfolios under their new names
ledger -f my.ledger -X EUR balance Assets       # the same, valued in euros at the last price
ledger -f my.ledger balance Income              # the salary, out of Income:Unknown
```

> **Good to know**
>
> - **`hw` writes the journal whole each time, to a new file.** A transaction
>   that confirms, one that is replaced, and a reorganisation of the chain
>   all show in the next file. So delete the old file, then run
>   `exportjournal` again, or let `hw`
>   [keep the journal up to date](#a-journal-kept-up-to-date). Do not edit
>   the file: you lose your changes when you delete it. Keep them in a
>   journal of your own.
> - **Post nothing else to the accounts of the portfolios.** The balances at
>   the end count the entries of `hw` alone. An entry of your own that posts
>   to `Assets:hw:wallet0:portfolio0` makes ledger refuse the file. Post to
>   `Income:Unknown` or `Expenses:Unknown` instead, as the example above does.
> - **A payment with two tags that have different accounts is not filed.**
>   `hw` cannot tell which account you mean, and cannot split the amount. The
>   payment stays in `Expenses:Unknown` or `Income:Unknown`, where you see
>   it. When the two tags have the same account, `hw` files the payment
>   there.
> - **A tag has one account, whichever way the money goes.** `hw` posts a
>   payment you received with the tag `rent` to `Expenses:Housing:Rent`, as a
>   negative amount. So a refund lowers the expense, as accounting expects.
> - **A tag files what goes to others or comes from them, and nothing else.**
>   The fee stays in `Expenses:Fees:Mining`, and the accounts of the
>   portfolios do not change. A payment between your own addresses has nothing
>   to file.
> - **A payment you received has one posting, however many addresses it came
>   from.** When one of those addresses is a contact, the tags of that
>   contact file the whole payment, since a transaction most often has one
>   sender. When those addresses are contacts whose tags have two different
>   accounts, the payment stays in `Income:Unknown`.
> - **A line of the table needs its header.** The configuration file that
>   `hw` writes shows `# [journal-accounts]` as a comment. `hw` does not read
>   a line for a tag below it until you remove the `#` of that header. `hw`
>   warns about such a line on each command, as
>   [Configuration](configuration.md#the-configuration-file) shows.
> - **No tag files a payment under `Assets:hw`.** These are the accounts of
>   the portfolios, whose balances the journal states. `hw` refuses such a
>   line of the table.
> - **A tag you rename keeps its old name in the table.** `hw` does not
>   write the table. After [`renametag`](tags.md#hw-renametag), change the line
>   yourself, or its payments go back to the unknown accounts.
> - **The table stays on this computer.** It is in the configuration file,
>   not in the database, so [`exportwallet`](wallets-and-portfolios.md#hw-exportwallet) does not
>   carry it. The names of your accounts belong to your books. A tag of the
>   table need not be a tag of the wallet yet.
> - **The journal holds no price and no cost.** `hw` would have to ask a
>   server for prices, and the rules for the cost of a coin differ from one
>   country to the next.
> - **The fee of a payment you received is not yours.** Its payer paid it,
>   and it has no posting. A transaction that also spends coins of another
>   wallet has no posting for its fee either, since `hw` cannot tell who paid
>   it. `hw` then posts all that left the portfolio to `Expenses:Unknown`, or
>   to the account of a tag of the transaction.
> - **The dates may run a little out of order.** A block may be dated before
>   the block under it, as [`txs`](transactions.md#hw-txs) explains. The entries keep the
>   order of the chain. That is why the balances are stated once, at the end:
>   a tool that checks balances by date would fail on a balance stated between
>   two such entries.
> - **A transaction without a label is named after an address label only
>   when it pays no one else.** The change of a payment may come back to a
>   labelled address of yours, and that label does not say who the payment
>   went to.
> - **A label is written on one line.** A line break in a label becomes a
>   space, and so does a run of spaces. A label can come from a file, and a
>   line break would let it add lines to the journal.
> - **A few signs of a label are written as codes for hledger.** hledger
>   reads the journal too, and reads more in it than ledger: a `;` ends the
>   name of an entry, and in a note, `[2019-01-01]` or a comma followed by
>   `date:2019-01-01` gives a posting another date. So a `;` in the name of
>   an entry is written `\x3b`. In a note, a `[` is written `\x5b`, and a
>   comma `\x2c`: hledger then reads the whole name of a contact, such as
>   `Smith\x2c John`. A label of a file of another wallet could otherwise
>   move a payment to another year in a report of hledger.
> - **The journal tells your history.** `hw` makes it readable by you alone.

## A journal kept up to date

A journal is a text file that lists your transactions as accounting entries.
[ledger], the command-line accounting program, reads it and makes reports
from it. [`exportjournal`](#hw-exportjournal) writes such a journal once, and
the file is out of date after the next sync. `hw` can keep a journal up to
date for you instead. The last question of the [setup](quick-start.md#set-up-hw) asks
whether you want it. `setconfig --journal` turns it on later:

```console
$ hw setconfig --journal
journal: true
Written to /home/you/.hw/config.toml
hw now keeps a journal for ledger at /home/you/.hw/portfolios.ledger
```

`hw` writes the journal to `~/.hw/portfolios.ledger` at once, next to the
database. It then writes the journal again after each command that changes
what it holds. The file is the one `exportjournal` writes, byte for byte.
Include it once in a journal of your own, and your reports are up to date
after every sync:

```
include ~/.hw/portfolios.ledger
```

| Command | What it changes in the journal |
|---|---|
| [`sync`](wallets-and-portfolios.md#hw-sync), [`recover`](wallets-and-portfolios.md#hw-recover) | The transactions of the chain: new ones, confirmations, and the ones replaced or dropped |
| [`label`](addresses.md#hw-label) | The name of an entry |
| [`tag`](tags.md#hw-tag), [`untag`](tags.md#hw-untag), [`renametag`](tags.md#hw-renametag), [`deletetag`](tags.md#hw-deletetag) | The tags of an entry, and the account a tag files a payment under |
| [`newcontact`](address-book.md#hw-newcontact), [`deletecontact`](address-book.md#hw-deletecontact) | The contact that an entry names. The tags of a contact can also file a payment under an account |
| [`importwallet`](wallets-and-portfolios.md#hw-importwallet) | Labels, tags and contacts of a file |
| [`deletewallet`](wallets-and-portfolios.md#hw-deletewallet), [`deleteportfolio`](wallets-and-portfolios.md#hw-deleteportfolio), [`restoredatabase`](#hw-restoredatabase) | The portfolios the journal covers |
| [`setconfig`](wallets-and-portfolios.md#hw-setconfig) `--host` | The networks the journal covers |

No other command changes the journal. A payment you prepare, sign or send is
not in it yet. It enters the journal with the sync that finds it on the chain.

**`hw` never refuses this journal.** `exportjournal` is refused while
[a sync is needed first](#hw-exportjournal). `hw` still writes the journal it
keeps in that case, since ledger refuses a journal that includes a missing
file. That journal can then miss a transaction until the next `sync`, which
writes it again. So give your accountant a file of `exportjournal`.

**The next command writes a journal that is missing.** Before each command,
`hw` looks for the file, and writes it when it is not there. So `hw` writes
the journal at your first command after the setup, after you set
`journal = true` in the configuration file by hand, and after the file was
deleted. Any command does this, even a listing. `hw` does not wait for a
sync, because ledger refuses a journal that includes a missing file.

**The next command also writes the journal again when its accounts changed.**
The table `journal-accounts` of the configuration file
[gives tags an account](#hw-exportjournal), and you write it by hand. The
journal names these tags and their accounts in its first comment. Before each
command, `hw` compares that comment with the configuration file, and writes
the journal again when they differ. So a line you add to the table shows in
ledger after your next command, whatever the command.

**One exception: a command that does not wait for another one.** A listing,
`tags`, `showconfig` or `show` that runs
[while another command works on the database](command-line.md#one-command-at-a-time)
writes no journal, and says nothing of it. The next command writes it.

`hw` does not write a journal that did not change, so the file keeps the time
of its last real change. `hw` puts the new file in place of the old one in
one step, so ledger never reads half a journal. `--journal` sets the key
`journal` of the [configuration file](configuration.md#configuration).

`hw setconfig --no-journal` turns the journal off, and `hw` removes the
file. If the file stayed, your own journal would still include it, and it
would fall further behind your wallet with each sync.

> **Good to know**
>
> - **The file belongs to `hw`, not to you.** `hw` replaces it without
>   asking. It never does that to a file you name. Do not edit the file, and
>   keep your own entries in your own journal.
> - **`hw` keeps no journal unless you ask.** The file tells your whole
>   history in plain text, so `hw` makes it readable by you alone.
> - **A journal that cannot be written does not stop a command.** The
>   command is still done, and `hw` warns on stderr that the journal is out
>   of date. `hw setconfig --journal` writes it again.
> - **Most commands leave a journal that is in place alone.** Any command
>   writes a journal that is missing, or one whose accounts differ from the
>   configuration file. Otherwise, only the commands of the table write the
>   journal again. A listing then reads no transaction for it.
> - **A journal turned off by hand stays where it is.** Only
>   `setconfig --no-journal` removes the file. Delete it yourself after you
>   set `journal = false` in the configuration file.
> - **The dates follow the time zone of the computer.** When the time zone
>   changes, the journal keeps the dates of the old zone. `hw` writes the
>   dates of the new zone at the next command that changes the journal.
> - **`hw` reads and writes the whole journal each time.** This takes longer
>   as the history grows. With many thousands of transactions, each command
>   of the table may take a second or so longer.
> - **The offline computer needs no journal.** It has no history to write.

## `hw report`

`hw report FILE` writes a report to a new PDF file. Print it, keep it with
your records, or hand it to a tax office, an accountant or the other side of
a payment. There are three reports, in one style, and an option says which
one to write:

| Option | Report |
|---|---|
| `--balances` | A balance statement: what every portfolio of every wallet held on a day, on each network, and what each of its addresses held |
| `--transactions` | An account statement: the transactions of every portfolio over a period, with the balance after each, between an opening and a closing balance |
| `--payment TXID` | A payment confirmation: what one transaction paid, to which addresses and on which day, with what lets anyone check it on the chain |

```console
$ hw report balances-2025.pdf --balances --date 2025-12-31
Written to balances-2025.pdf
$ hw report statement-2025.pdf --transactions --from 2025-01-01 --to 2025-12-31
Written to statement-2025.pdf
$ hw report rent-november.pdf --payment a1075db5
Written to rent-november.pdf
```

| Option | What it adds |
|---|---|
| `--date YYYY-MM-DD` | With `--balances`: the statement is for the end of that day. Without it, the statement is for now. |
| `--from YYYY-MM-DD` | With `--transactions`: the first day of the period. Without it, the first day of the month of `--to`, or of the current month. |
| `--to YYYY-MM-DD` | With `--transactions`: the last day of the period. Without it, the period runs up to now. |
| `--tag TAG` | With `--transactions`: only the transactions that have this [tag](tags.md). With `--balances`: only the addresses that have it. Give it once for each tag. |
| `--address-tag TAG` | With `--transactions`: only the transactions that spend from or pay an address that has this tag, or a contact that has it. |
| `--untagged` | With `--transactions`: only the transactions left to sort, as [`txs --untagged`](transactions.md#hw-txs) lists them. With `--balances`: only the addresses that have no tag. |
| `--wallet M` | Reports on `walletM` only. Without it, every wallet, or with `--portfolio`, the wallet of the active portfolio. With `--payment`: the side the confirmation is for. |
| `--portfolio N` | Reports on `portfolioN` only, of the wallet `--wallet` names, or of the wallet of the active portfolio. With `--payment`: the side the confirmation is for. |
| `--holder NAME` | Names who holds the wallets. Without it, the report names nobody. With `--payment`: the payer of a payment you sent, the recipient of one you received. |
| `--price NETWORK=PRICE` | The price of one coin of a network, such as `btc=87500`. Give it once for each network. With `--payment`: the one price of the network of the payment. |
| `--currency CODE` | The currency of the prices, such as `CHF`. It goes with `--price`. |
| `--price-source TEXT` | Where the prices come from, to say on the report. It goes with `--price`. |
| `--counterparty NAME` | With `--payment`: names the other side. It is the recipient of a payment you sent, and the payer of one you received. |
| `--purpose TEXT` | With `--payment`: what the payment is for, such as the number of an invoice. |
| `--address ADDRESS` | With `--payment`: confirms only what the transaction pays to this address. Give it once for each address to list. |

`hw` works out the three reports from the transactions it has synced, so run
[`sync`](wallets-and-portfolios.md#hw-sync) first. All three count confirmed transactions only.

**The balance statement** says what you held on one day. It is the
declaration of assets that a wealth tax asks for. It goes from the general
to the detail:

- The facts: the holder, the date the statement is for, when and by whom it
  was made, its reference, the wallets and the assets it covers.
- A summary: the balance of each asset, Bitcoin and Bitcoin Cash, and how many
  addresses hold coins.
- The balance of each portfolio, with its description, and the total of each
  asset.
- The balance of each address that holds coins, with its
  [path](addresses.md#hw-addresses) and its label, and the total of each portfolio.
- The blocks the statement rests on, each with its height, its date and its
  hash.
- Notes that say who prepared the statement and how the balances were worked
  out.

Without `--date`, the balance statement is for now. With `--date`, it is for
the end of that day on the clock of this computer. So `--date 2025-12-31`
tells what the wallet held as the year 2025 ended. The day must be over. The
statement writes that moment as `31 December 2025, 24:00`, with the offset of
the clock from UTC that night.

The balance of an address on a day is what the transactions up to that day
paid to it, less what they spent from it. A statement for a day counts the
blocks dated on that day or before. A statement for now says in a note how
many unconfirmed transactions it left out, and what they would change.

**A statement of some addresses.** With `--tag`, the balance statement lists
only the addresses that have a [tag](tags.md).
With `--untagged`, it lists only the addresses that have none. These are the
addresses that [`balances`](addresses.md#hw-balances) lists with the same options. Use
them for the statement of one group of coins. For instance, the accountant
of a business gets what the coins of the business held as the year ended,
and does not see the rest of the wallet.

```console
$ hw report kyc-2025.pdf --balances --tag kyc --date 2025-12-31
Written to kyc-2025.pdf
```

Run `hw balances` with the same options first. The statement lists the same
addresses, with what they held on its day. You can give `--tag` several
times. With `--untagged` too, the statement also lists the addresses that
have no tag.

Such a statement is still a balance statement, and keeps its title. Each
address has its whole balance, and the totals add up. It differs in how it
describes itself:

- The line above the title reads "Statement of cryptocurrency holdings,
  selected by tag". The facts say which addresses it lists, as in "Only those
  tagged kyc", and so does the first note on the figures.
- A total is named `Total` alone. It is the total of the addresses listed,
  and not what a portfolio or the wallet holds.
- A portfolio that holds nothing at these addresses is not listed.
- A statement for now gives no count of the unconfirmed transactions it left
  out.

It takes `--price`, as any balance statement does, and then needs a price
for each asset that these addresses hold. It does not take `--address-tag`,
which selects transactions.

**The account statement** lists the transactions of a period, with the
balance after each. It is like the statement a bank sends each month, for a
wallet that no bank holds. Each portfolio on each network is one account.
The statement goes from the general to the detail too:

- The facts: the holder, the period, when and by whom the statement was made,
  its reference, the wallets and the assets it covers.
- A summary: for each asset, the opening balance, what was received from
  others, what was sent to others, the closing balance, and how many
  transactions the period has.
- The same four amounts for each portfolio, and the total of each asset. A
  row above the total states what moved between the portfolios.
- The account of each portfolio: its opening balance, then each transaction
  with its date, what it is, what the portfolio received or sent, and the
  balance after it, then the totals and the closing balance.
- The blocks the statement rests on, and notes that say how it was worked
  out.

Without `--from` and `--to`, the account statement is for the current month,
up to now. `--from` gives the first day of the period and `--to` its
last day, on the clock of this computer. `--from` alone gives a period that
runs up to now. `--to` alone gives the month of that day, from its first day:

```console
$ hw report october.pdf --transactions --to 2025-10-31
Written to october.pdf
```

The opening balance is the balance a balance statement gives for the day
before the period. The closing balance is the one it gives for the last day.
So the statements of two months in a row fit together: the first closes on
the balance that the second opens with.

Each line describes its transaction by its [label](addresses.md#hw-label). When the
transaction has none, the line uses the label of the
[contact](address-book.md#hw-contacts) it pays or came from, or else the label of the
address that received it. Without any label, the description is `Payment received`,
`Payment sent` or `Internal transfer`. The journal of
[`exportjournal`](#hw-exportjournal) names its entries the same way. Below
the description are the txid in full and the height of the block, so that a
reader can check the line against the chain. An amount sent includes the
fee, and the line states the fee when the portfolio paid it.

A payment from one portfolio to another is a transfer: the money stays
yours. It is a line of both accounts, sent by the first and received by the
second, and each account adds up on its own. Each of the two lines names the
other portfolio: `Transfer to portfolio1` and `Transfer from portfolio0`.
With a label, the line keeps it, as in `Nest egg (transfer to portfolio1)`.
The amounts of an asset leave the transfer out: they are what your
portfolios received from others and sent to others. Only its fee counts,
as sent. So a reader who takes "Received" for income is not misled. In the
table of the portfolios, the row `Transfers between portfolios` takes what
moved off both columns, between the portfolios and their total:

```
PORTFOLIO                      OPENING BALANCE    RECEIVED        SENT  CLOSING BALANCE
portfolio0                          0.00000000  0.00050000  0.00041000       0.00009000
portfolio1                          0.00000000  0.00040000  0.00000000       0.00040000
Transfers between portfolios                   -0.00040000 -0.00040000
Total Bitcoin                       0.00000000  0.00050000  0.00001000       0.00049000
```

**A statement of some transactions.** With `--tag`, `--address-tag` or
`--untagged`, the account statement lists only some of the transactions:
those that [`txs`](transactions.md#hw-txs) lists with the same options. Use them for the
statement you hand to the accountant of a business, who must not see the
rest of the wallet:

```console
$ hw report business-2025.pdf --transactions --tag business --from 2025-01-01 --to 2025-12-31
Written to business-2025.pdf
```

The three options add up, as they do in `txs`: the statement lists the
transactions that match any one of them. Run `hw txs` with the same options
first. Of the transactions that `txs` lists, the statement has those that
are confirmed and in its period, for each portfolio.

Such a statement differs from a whole account statement:

- It is titled "Digital Asset Transaction Statement", under the line
  "Statement of cryptocurrency transactions, selected by tag". Its facts say
  which transactions it lists, as in "Only those tagged business", and so
  does its first note on the figures.
- It states no balance: no opening balance, no closing balance, and none
  after a line. The transactions it leaves out changed the balances too. So
  an opening balance and the lines listed would not add up to the closing
  balance.
- Its summaries give what the lines received, what they sent, and the net
  amount, for each asset and for each portfolio. The lines of each portfolio
  end with their totals.
- It does not take `--price`, since a price values a closing balance.

A payment from one of your portfolios to another can be listed for both
portfolios. A tag on the transaction lists it for both. A tag on an address
lists it for the portfolio of that address only.

**The payment confirmation** states what one transaction paid. It is like
the advice a bank prints for one transfer, for a wallet that no bank holds.
Send it to the person you paid, or file it with the invoice it settles.
`--payment` names the transaction by its txid or its
[short id](command-line.md#short-ids), as [`txs`](transactions.md#hw-txs) lists it:

```console
$ hw report rent-november.pdf --payment a1075db5 \
     --holder "Jane Doe" --counterparty "ACME Ltd" \
     --purpose "Invoice 2025-014"
Written to rent-november.pdf
```

For a payment to one address, the confirmation fits on one page. It holds:

- The facts: the payer, the recipient, the purpose, the date of the payment,
  the amount paid, the asset, when and by whom the confirmation was made, and
  its reference.
- Each address paid with its amount, and their total. Below them, the fee and
  what left the wallet in all.
- The txid, whole, the block of the transaction with its height, its date and
  its hash, and how many confirmations it has.
- Notes that say who prepared the confirmation, and how anyone can check the
  payment on the chain.

For a payment you received, the report is a receipt instead, titled "Digital
Asset Payment Receipt". It lists what the transaction paid to your addresses,
and states no fee, since the payer paid it.

`--holder` names you, and `--counterparty` the other side: the recipient of a
payment you sent, the payer of one you received. `--purpose` says what the
payment is for. The report shows a name and a purpose only when you give
them.

A transaction may pay several addresses, for instance when you made it with
several recipients. With `--address`, the confirmation lists only what the
transaction pays to that address, so that one supplier does not read what
another was paid. Give it once for each address to list:

```console
$ hw report acme.pdf --payment a1075db5 \
     --address 1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU
Written to acme.pdf
```

The confirmation then states what the other payments of the transaction add
up to, without their addresses.

**One wallet or one portfolio.** A report covers every portfolio of every
wallet, whichever portfolio is active. `--wallet` and `--portfolio` narrow
it down to one wallet or to one portfolio, as they do for the file of
[`exportwallet`](wallets-and-portfolios.md#hw-exportwallet):

```console
hw report all.pdf --balances                          # every wallet
hw report business.pdf --balances --wallet 1          # every portfolio of wallet1
hw report savings.pdf --transactions --portfolio 2    # portfolio2 of the wallet of the active portfolio
hw report till.pdf --transactions --wallet 1 --portfolio 0   # portfolio0 of wallet1
```

A statement that is narrowed down says so. Its facts read `wallet1 only` or
`portfolio2 only`, and a note says that the holder has other wallets and
portfolios. Its reference differs from that of the report of everything.

For a payment confirmation, the two options say which side the report is for.
Without them, the report is for all your wallets together. A payment from
one of your portfolios to another then pays nobody else, so `hw` refuses it.
With them, the same transaction is a payment. Name the portfolio that paid,
and the report is a confirmation. Name the one that was paid, and it is a
receipt:

```console
hw report sent.pdf --payment a1075db5 --portfolio 0       # portfolio0 paid: a confirmation
hw report received.pdf --payment a1075db5 --portfolio 1   # portfolio1 was paid: a receipt
```

**The value.** `hw` knows no price and asks no server for one. A tax office
names the price it wants, and most publish it. Give the price of a coin of
each network with `--price`, and their currency with `--currency`:

```console
$ hw report balances-2025.pdf --balances --date 2025-12-31 \
     --holder "Jane Doe" \
     --price btc=87500 --price bch=420.50 --currency CHF \
     --price-source "Rate list of the tax administration, 31 December 2025"
Written to balances-2025.pdf
```

The balance statement then states the price and the value of each asset and
their total, and the value of each portfolio. The account statement states the
price and the value of each closing balance, and their total. A payment
confirmation states the value of each amount and of their total, with the
price beside it. A payment is in one asset, so it takes one price, that of
its network. You choose the price for the day of the payment. A value is the
balance times the price, rounded to the hundredth. Type a price with a point
before its decimals and no thousands separator, as in `87500.50`. A price
takes at most 12 digits before its point and 8 after it.

**The title.** A report says at its top what kind of asset it is about. A
balance statement is titled "Digital Asset Balance Statement", under the line
"Statement of cryptocurrency holdings". An account statement is titled
"Digital Asset Account Statement", under the line "Statement of cryptocurrency
transactions". A payment confirmation is titled "Digital Asset Payment
Confirmation", under the line "Confirmation of a cryptocurrency payment". The
title is at the foot of each page too. So nobody takes a report for the
statement of a bank account, even from one page of it.

**Who made it.** A report looks like one a bank sends, and no bank made it.
So it says that the holder prepared it from public blockchain data, and that
nobody audited it. It says that the wallets are self-custody wallets, whose
keys the holder keeps, and not accounts at an exchange or with an online
wallet. It says that it covers these wallets alone. A payment confirmation
says the same of the payer, or of the recipient for a receipt. It also says
that the blockchain does not tell who holds an address, so the names on it
are as you gave them.

**The reference.** A report has a reference such as `3F9A-52C1`, in its facts
and at the foot of each page. `hw` works it out from the date or the period,
the holder, the balances or the transactions, and the prices. For a payment
confirmation, it works the reference out from the transaction, the names,
the purpose, the amounts and the price. Two reports with the same reference
state the same figures, so you and a tax office can tell which one you both
have. The labels of a statement are not in its reference: a statement made
again after you change a label keeps its reference. A report for a past day
or a past period keeps its reference however often you make it, as long as
nothing in it changes. So does a payment confirmation, while its transaction
gains confirmations.

**The last sync.** A statement goes by the last sync of each portfolio it
covers, on each network. A portfolio can be behind the others: the sync that
follows a payment reads only the portfolios of that payment, and a sync
leaves a portfolio out when its server fails. `hw` refuses a statement for
the end of a day when the last sync of one of its portfolios stopped on that
day or before it. That portfolio knows nothing of the rest of the day, and
the statement could miss a payment. The message names the portfolio and the
network:

```console
$ hw report balances-2025.pdf --balances --date 2025-12-31
Error: The last sync of portfolio1 on btc reached a block dated 14 November
2025, and the statement is for the end of 31 December 2025: it could miss
transactions. Run hw sync first
```

Run [`sync`](wallets-and-portfolios.md#hw-sync) without options, which brings every portfolio up to
date, then `report` again. Or narrow the statement down with `--wallet` and
`--portfolio`, to the portfolios that are up to date: a portfolio that the
statement leaves out does not hold it back.

```console
$ hw report savings-2025.pdf --balances --date 2025-12-31 --portfolio 0
Written to savings-2025.pdf
```

The same holds for the last day of an account statement, the day of `--to`.
A statement for now is not refused for the day of a sync: it names the block
that every portfolio it covers has reached.

`hw` refuses a statement, for a day or for now, when it counts a transaction
of a block above the block where the last sync of one of its portfolios
stopped. That portfolio could have a transaction between the two blocks that
`hw` has not read, and the statement would show its portfolios at two
different states of the chain:

```console
$ hw report balances.pdf --balances
Error: The last sync of portfolio1 on btc stopped at block 800002, and the
statement counts a transaction of block 800003: it could miss transactions. Run
hw sync first
```

Run `sync` without options, then `report` again. The block that counts is the
last one with a transaction of any portfolio, so the statement of
`portfolio1` alone is refused too. A statement narrowed down to the
portfolios that reached that block is made. When no transaction lies above
the block of the portfolio that is behind, the statement is made.

`hw` refuses a statement, for a day or for now, when the last sync of one of
its portfolios reached a block that the chain replaced since. The chain
sometimes replaces its last blocks with others. A sync that then reads one
portfolio only, as the sync that follows a payment does, or as when its
server fails partway, leaves the other portfolio with the balances of the
blocks that were replaced. The statement would add up the balances of two
states of the chain, which the wallets never held together:

```console
$ hw report balances.pdf --balances
Error: The block that the last sync of portfolio1 on btc reached, at height
800001, was not in the chain at a later sync of another portfolio: the statement
would count blocks that the chain may have replaced. Run hw sync first
```

Run `sync` without options, then `report` again. A portfolio that the
statement leaves out counts here too when it has a confirmed transaction on
the network: the blocks of every portfolio say where a statement stops.
[`activity`](transactions.md#hw-activity) is refused in the same way, for
the portfolio that it shows.

A payment confirmation is refused in the same way, with `the confirmation` in
place of `the statement`. The payment could be in one of the blocks that were
replaced: the chain may then not have it, and the report would certify a
payment that nobody received. The portfolios that count are all those of the
side that the report is for, also one that does not have the transaction. That
one could be the portfolio that was paid, which `hw` cannot tell before its
sync: a payment between two of your portfolios would pass for a payment to
somebody else. For the same reason, `hw` refuses a confirmation when a
portfolio of that side stopped under the block of the payment, or never synced
its addresses:

```console
$ hw report transfer.pdf --payment def7e21b
Error: The last sync of portfolio1 on btc stopped at block 800000, and the
confirmation counts a transaction of block 800001: it could miss transactions.
Run hw sync first
```

Run `sync` without options, then `report` again. A portfolio that `--wallet` or
`--portfolio` leaves out does not hold a confirmation back, and neither does
one that is behind the others and read the block of the payment. The rule about
the end of a day is for the statements alone.

`hw` refuses a statement or a confirmation when one of its transactions has an
address of a portfolio it covers, and the last sync of that portfolio did not
count the address as its own. This happens when a portfolio gives out an
address with [`receive`](addresses.md#hw-receive) after its last sync, and the
address was paid before. `hw` then knows whose the address is, but the
portfolio did not read the payment, and the report would show it as a payment
to somebody else:

```console
$ hw report transfer.pdf --payment 6b7eadc7
Error: The transaction 6b7eadc7 on btc has an address of portfolio0, which the
last sync of portfolio0 did not count as its own: the confirmation would count
it as an address of somebody else. Run hw sync first
```

Run `sync` without options, then `report` again. A portfolio that `--wallet` or
`--portfolio` leaves out holds nothing back here either. A statement for the
end of a day looks only at the blocks that it counts. A statement for now also
looks at the unconfirmed transactions, since it states what they would change.
[`activity`](transactions.md#hw-activity) is refused in the same way, for the
portfolio that it shows.

[`exportjournal`](#hw-exportjournal) and [`exportsheet`](#hw-exportsheet) are
refused by the same rules as a statement for now, since their files go to an
accountant too. They always cover every portfolio, so no option leaves out the
one that is behind, and no filter of tags does.

`hw` knows this from the syncs themselves. Each sync of a portfolio asks its
server about the block that the last sync of every other portfolio of the
network reached, and `hw` keeps the answer with that portfolio: whether the
block is still in the chain. The heights of the blocks do not matter, so two
portfolios that stopped at different heights are seen too. A block that the
server does not have yet counts as replaced: a sync with a server that is
behind gives the same refusal. The refusal ends with the next sync of the
portfolio that it names, or when a later sync of another portfolio finds the
block in the chain again. Until then, [`txs`](transactions.md#hw-txs) and
[`coins`](coins.md#hw-coins) count the confirmations of that portfolio no
further than the block that its own last sync reached, even when `hw` knows a
newer block.

`hw` also refuses a statement, for a day or for now, when a portfolio it
covers has an address on a network and never synced there, while another
portfolio did:

```console
$ hw report balances.pdf --balances
Error: The addresses of portfolio1 on btc were never synced: the statement could
miss their transactions. Run hw sync first
```

The statement would show that portfolio with a balance of zero, which `hw`
never asked a server about. A portfolio that has no address on a network and
never synced there holds no statement back. Once a portfolio has synced on a
network, the rules above about the day and about the last block counted hold
for it, also when it has no address there. A network that no portfolio ever
synced with, as on an offline computer, holds no statement back either: the
statement is made, and says that the network is not synchronised.

**The blocks.** A report names the blocks it rests on, on each network, by
their height and their hash: the block the last sync reached, and the last
block with a transaction of your wallets that it counts. When the portfolios
of a statement stopped at different blocks, the block of the last sync is the
lowest of them, the one that every portfolio has reached. A payment
confirmation names the block the newest sync of the network reached, which
its confirmations are counted up to. The last block with a transaction can be
dated days before the date of the report: the blocks after it hold nothing of
yours, and a note of the report says so. An account statement also names the
last such block before its period. A payment confirmation names the block of its transaction. The hash
lets a reader check the report against the chain. `hw` asks the server for
the hashes it does not have. This is the only thing that a report asks of a
server. `hw` takes a hash only when the chain of the server still has the block
that the newest sync of the network reached. Otherwise the chain may have
replaced the block of a payment, and the report says that the hash is not
available. Run `sync`, then `report` again.

**The look.** A report is a plain document on A4 paper, with one typeface, in
black and one dark blue. Every amount is in coins with eight decimals, in a
column aligned on the right, and a total stands between a rule and a double
rule. Each page names its report, and gives its number and the number of
pages.
A heading is never the last thing on a page: it moves to the next page with
the start of what it heads, such as the first row of a table. A row that does
not fit at the foot of a page moves whole to the next page. A label is
printed whole, however long it is: a row higher than a page goes on to the
next page, below the titles of the columns again. The first page
has the logo of `hw` at its top right, small, in the dark blue and the grey
of the report: the bits of the two letters as two rows of squares, then the
name. Nothing else names `hw`. The other pages do not, and the properties of
the file name no program. The file carries its typeface, Liberation Sans, so
it looks the same on every computer and on paper. The typeface is compiled
into `hw`. It is free to ship and to embed, under the SIL Open Font License,
whose text is in the folder `fonts` of the source.

> **Good to know**
>
> - **A balance statement of a tag uses the tags as they are now, even for a
>   day in the past.** `hw` keeps no history of the tags. A statement for the
>   end of last year lists the addresses that have the tag today, with what
>   they held that day. An address you tagged since then is in it, and an
>   address you took the tag off is not.
> - **`hw` refuses a statement for a day when the last sync of a portfolio it
>   covers stopped on that day or before it.** That portfolio then knows
>   nothing of the rest of the day, and the statement could miss a payment.
>   Run `sync`, then `report` again, or narrow the statement down to the
>   portfolios that are up to date, as **The last sync** explains above. The
>   same holds for the last day of an account statement.
> - **`hw` refuses a statement that counts a transaction above the block
>   where the last sync of a portfolio it covers stopped.** A statement for
>   now is refused that way too. Run `sync`, then `report` again, as **The
>   last sync** explains above. The last block with a transaction that a
>   statement names is then never higher than the block of the last sync.
> - **`hw` refuses a statement when the last sync of one of its portfolios
>   reached a block that the chain replaced since.** A later sync of another
>   portfolio no longer found that block in the chain, and the statement
>   would add up balances of both states. Run `sync`, then `report` again, as
>   **The last sync** explains above.
> - **`--date` is the day of a balance statement, and `--from` and `--to` the
>   period of an account statement.** `hw` refuses a date option that does
>   not go with the report, so that it never ignores one without telling
>   you. A payment confirmation takes none: its date is that of its
>   transaction. In the same way, `--counterparty`, `--purpose` and
>   `--address` go with `--payment` alone.
> - **A payment confirmation needs a transaction in a block.** A transaction
>   that is not confirmed yet could still be replaced, and the report would
>   confirm a payment that never happened. Run `sync` once the transaction
>   is in a block. `hw` also refuses a transaction that was replaced or
>   dropped.
> - **`hw` refuses a payment confirmation until each portfolio of its side has
>   read the block of the payment.** Without that, `hw` cannot tell whether
>   the payment went to one of your own portfolios, or whether the chain
>   still has it. Run `sync`, then `report` again, as **The last sync**
>   explains above.
> - **A payment confirmation uses none of your labels.** A statement
>   describes a transaction by its [label](addresses.md#hw-label) or by a
>   [contact](address-book.md#hw-contacts), since it goes to your accountant. A confirmation
>   goes to the other side, and a label is a private note. It shows the names
>   and the purpose you type, and nothing else.
> - **A payment confirmation lists no change.** What the transaction returns
>   to you is no payment. A reader who looks the transaction up sees one
>   output more than the confirmation lists, and a note says why.
> - **`hw` writes no confirmation for a transaction that spends coins of
>   yours and coins of others.** It cannot tell who paid what, so it refuses
>   the transaction.
> - **A transaction between your own addresses is no payment.** `hw` refuses
>   it, and tells how to confirm it when it goes from one portfolio to
>   another.
> - **A payment from one portfolio to another is in both accounts** of an
>   account statement, and in neither amount of the asset. The asset counts
>   its fee alone, as sent.
> - **A transfer is taken off only when the statement has both accounts.**
>   With `--wallet` or `--portfolio`, a transfer to a portfolio left out is
>   counted as sent, and one from it as received: for what the statement
>   covers, the money went out or came in. A statement by tag takes a
>   transfer off when it lists it for both portfolios.
> - **A payment to another portfolio and to somebody else at once** is a
>   transfer in part. Its line says so, as in
>   `Payment sent (in part a transfer to portfolio1)`, and the asset counts
>   as sent what went to others.
> - **A portfolio has the same figures in a narrowed report as in the report
>   of everything.** `hw` works every report out from the history of every
>   portfolio, then shows the portfolios that `--wallet` and `--portfolio`
>   name. So the line of a payment to a portfolio left out still names
>   that portfolio, as in `Transfer to portfolio1`.
> - **`--wallet` or `--portfolio` that names everything changes nothing.** In
>   a database of one wallet, `--wallet 0` gives the report of everything,
>   with the same reference.
> - **An account statement values its closing balances alone.** The prices
>   are those of the end of the period, and each transaction would need the
>   price of its own day.
> - **A line of an account statement may be dated just outside the period.**
>   The statement counts whole blocks at both ends, as the note on the dates
>   of blocks below explains.
> - **Every network the wallet holds coins on needs a price**, once you give
>   one. A total that left an asset out would look complete. A network
>   without coins needs none.
> - **The addresses have no value beside them.** A tax office asks for the
>   total. The total of an asset is worked out from its total balance, so it
>   may differ by a hundredth from the sum of the portfolios above it.
> - **The statement shows the test networks `hw` shows.** A price of 0 for a
>   test network keeps its coins out of the total. To leave a test network
>   out, [hide it](wallets-and-portfolios.md#shown-and-hidden-networks) and write the statement again.
> - **A server that does not answer does not stop a report.** `hw` writes the
>   report all the same, and the report says that the hash of a block is not
>   available. It says the same when the chain replaced the block that the
>   newest sync reached.
> - **A block may be dated before the block under it**, as
>   [`txs`](transactions.md#hw-txs) explains. A statement for a day finds the last block
>   dated on that day or before, and counts every block up to it. So it may
>   count a block dated a few minutes after midnight. Counting each block by
>   its own date could keep a payment and leave out the payment it spends
>   from, and show a balance the wallet never held.
> - **The balances are those of the history.** `hw` adds up the transactions
>   it has synced, and does not take the balances the server gives. A
>   statement of now counts confirmed transactions alone, so it agrees with
>   [`balances`](addresses.md#hw-balances) when nothing is unconfirmed.
> - **An address without a balance is not listed**, and a portfolio without
>   any is listed with a balance of zero. A network the wallet holds nothing
>   on is in the summary, with a balance of zero, and has no other table. In
>   an account statement, a portfolio that held nothing and had no
>   transaction has no account of its own.
> - **The typeface has the letters of Latin, Greek and Cyrillic.** A
>   character of another script in a label, a description or the name of the
>   holder, such as a Chinese or an Arabic one, is written as a question
>   mark.
> - **A report names no key and no fingerprint.** A balance statement holds
>   the addresses that hold coins, their paths and their labels. An account
>   statement holds the txids, and no address. A payment confirmation holds
>   one txid and the addresses it lists, without their paths.
> - **A report tells what you own**, and names you when you give `--holder`.
>   `hw` makes the file readable by you alone.
> - **`hw` never overwrites a report.** Give a new file name, or delete the
>   old file first.

[ledger]: https://ledger-cli.org/
