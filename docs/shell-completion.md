# Shell completion

This page is part of the [manual of `hw`](README.md).

The Tab key can complete what you type after `hw`. It completes the commands,
the options, and the values `hw` knows in advance, such as units, networks and
file names. It also completes [what your wallet holds](#what-it-offers).

## Set up your shell

Your shell needs a small script for it, which `hw` writes. Set it up once for
your shell, then open a new terminal.

**bash.** Add this line to `~/.bashrc`:

```bash
source <(hw --bash-completion-script hw)
```

**zsh.** Write the script to a directory of your own:

```console
mkdir -p ~/.zfunc
hw --zsh-completion-script hw > ~/.zfunc/_hw
```

Then add this directory to `fpath` in `~/.zshrc`, before `compinit` runs. With
Oh My Zsh, that is before the line that loads `oh-my-zsh.sh`. Without such a
framework, run `compinit` yourself:

```zsh
fpath=(~/.zfunc $fpath)
autoload -Uz compinit && compinit
```

**fish.** Write the script where fish looks for completions:

```console
mkdir -p ~/.config/fish/completions
hw --fish-completion-script hw > ~/.config/fish/completions/hw.fish
```

To check it, type `hw prepare` and press Tab. bash needs Tab twice. The shell
lists `preparesendall`, `preparesweep` and `preparetx`.

At each Tab, the script asks `hw` what to complete. So the same script still
works after you upgrade `hw`, and completes the new commands and options. The
script finds `hw` by its name, so `hw` must be on your `PATH`. To use an `hw`
that is not on your `PATH`, give its full path in place of the last `hw`: the
script runs that file exactly as written. Spaces in the path are fine. The
shell expands only a `~/` at its start.

## What it offers

Tab offers each command the values that it takes from your wallet:

- The networks `hw` shows, after `--network`.
- The indexes of your wallets, after `--wallet` for `switch` and
  `exportwallet`, and after `deletewallet`.
- The indexes of your portfolios, after `switch` and `deleteportfolio`, and
  after `--portfolio` for `switch` and `exportwallet`. They are the
  portfolios of the wallet that `--wallet` names, or else of the wallet of
  the active portfolio. For `importwallet` and `show`, `--wallet` and
  `--portfolio` name a wallet and a portfolio of a file. The database does
  not know them, so Tab offers no value there.
- The hashes of your pending transactions. `signtx` offers those to sign,
  `broadcast` those signed and not sent yet, and `exporttx`, `deletetx` and
  `pendingtxs --after` all of them.
- The transactions `bumpfee` can replace: your own payments on Bitcoin that
  are not in a block yet.
- Your coins. `lockcoin` offers the coins that you have not locked and that
  no pending transaction locks. `unlockcoin` offers the coins you locked.
  `--coin` offers the coins of the active portfolio that you can spend now,
  and `coins --after` all the coins of the active portfolio. After a short id
  and a colon, such as `a1075db5:`, Tab completes the index.
- Your addresses. `label` offers the receiving addresses. `show`, `signmsg`,
  `tag` and `untag` offer all of them. `--spend-from` offers the addresses of
  the active portfolio that hold coins you can spend now. `--change-back`
  offers every address of the active portfolio, and the words `largest` and
  `smallest`. `addresses --after` offers every address of the active
  portfolio, and `balances --after` those that hold coins.
- Your transactions. `label`, `tag`, `untag` and `show` offer them by their
  txid, and the pending ones by the hash `pendingtxs` shows. `show` offers
  your coins too. `report --payment` offers the transactions of the history,
  and `txs --after` those of the active portfolio.
- The contacts of your [address book](address-book.md). `send`, `sendall`,
  `preparetx` and `preparesendall` offer them for a recipient, and
  `deletecontact`, `label`, `tag`, `untag`, `show` and `contacts --after` for
  the contact they work on. After `--contact`, `label`, `tag` and `untag` offer
  the contacts alone for that address. For `send` and `preparetx`, Tab writes the
  recipient with the colon that comes before its amount, and no space after
  it. In bash, you can also type the start of a label. When your word starts
  no address of the address book and starts the label of one contact only,
  Tab replaces it with the address of that contact. Capital and small letters
  count as the same: `hw send Land` and Tab write the address of the
  landlord. When the word starts the labels of several contacts, Tab
  completes nothing, so type more of the label. It completes nothing too when
  the word starts the address of one contact and the label of another: type
  more of the word. zsh and fish complete a contact from the start of its
  address only.
- Your [tags](tags.md), wherever a command takes
  one: after `--tag`, `--address-tag` and `--spend-from-tag`, after
  `renametag` and `deletetag`, and after what `tag` and `untag` name. `tag`
  offers them for its first word too, since that word is a tag when
  `--color` colours it. A tag typed with a capital letter completes to its
  small letters. `--color` offers the six colours and `none`.

A file name completes from the working directory, or from your home directory
after `~/`. The `~/` stays as you typed it, and the shell expands it when the
command runs. `~alice/`, the home of another user, completes nothing.

`show` offers file names too. It leaves out a file whose name looks like a
hash, an address or a path, since `show` would read that name as one. Type
`./` first, and Tab offers the file.

Most values come from every portfolio, since the commands that take them find
their portfolio by themselves. Coin control is the exception. It refuses the
coins and addresses of another portfolio than the active one, so `--coin`,
`--spend-from` and `--change-back` offer those of the active portfolio only.

Tags belong to the whole database. So Tab offers every tag, whichever
portfolio is active, and whatever `--network` and `--type` say.
`--spend-from-tag` may therefore offer a tag that no address of the active
portfolio has, and the command then refuses it. The contacts belong to the
whole database too. After `--network`, Tab offers only the contacts of that
network.

The options that you type before the word narrow what Tab offers. `--network`
and `--type` narrow it to the accounts they name. The defaults of the
configuration do not apply here. Without an option, Tab offers the values of
every shown network, since you may still type the option after the word. Tab
offers nothing from a [hidden network](wallets-and-portfolios.md#shown-and-hidden-networks).

Tab offers hashes and coins by their [short ids](command-line.md#short-ids), such as
`a1075db5` and `a1075db5:1`, which every command takes. Eight digits are
easier to tell apart in a list than 64. Type a ninth digit, and Tab completes
the whole hash instead. Tab offers two hashes that share a short id in full,
since the command would refuse their short id. It does the same for a short
id that also names something Tab does not offer, such as a coin of another
portfolio after `--coin`.

`hw` offers at most 20 values for a word. When more than 20 start with what
you typed, it offers none: type more of the value, or copy it from a listing.
`hw` reads only the values that match, so a large wallet completes as fast as
a small one. The labels of the address book are the exception. `hw` reads
them all to complete a label, since an address book is small.

To complete what your wallet holds, `hw` reads your database. It changes
nothing in it, and it does not wait for another `hw` command to end, such as
a long `sync`.

## Colons in bash

bash splits a word at a colon. `hw` joins the word again, so a word with a
colon completes as it does in zsh and fish. Type `a1075db5:` and Tab, and
bash offers the indexes of the coins of that transaction. Type
`bitcoincash:q` and Tab, and bash completes the address. bash keeps what you
typed up to the colon, and adds the rest.

When you type a Bitcoin Cash address without its prefix, such as
`bitcoincash:`, Tab offers the address without the prefix. `hw` reads the
address either way.

When a transaction paid you several coins, Tab completes its short id up to
the colon, which bash writes `\:`. Press Tab again to list the coins, or type
the index. bash removes the backslash when the command runs, as it does in a
name with a space, such as `my\ savings`.

## Quotes in bash

Tab completes a word that starts with a quote too, such as the label of a
contact or the name of a file with a space:

```console
hw send "Coffee sh<Tab>           # becomes: hw send "1JCq8Aa9d9rg4T4XV93RV3DMxd5u7GkSSU:"
hw importwallet "my wal<Tab>      # becomes: hw importwallet "my wallet.json"
```

bash closes the quote itself. It closes it after the colon of a recipient
too: type the amount right after the quote. It also closes it after a
directory: go on typing right after the quote, and press Tab again. bash then
writes the word without quotes, with a backslash before each space:

```console
hw importwallet "work/my do<Tab>          # becomes: hw importwallet "work/my docs/"
hw importwallet "work/my docs/"wal<Tab>   # becomes: hw importwallet work/my\ docs/wallet.json
```

Between quotes, bash does not read `~` as your home directory, so Tab offers
no file of the home after `"~/`. Type `~/` without a quote.
