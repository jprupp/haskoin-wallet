# Keep your funds safe

This page is part of the [manual of `hw`](README.md).

- **The mnemonic is the only key to the funds.** `hw` never stores it. Without
  the database, the mnemonic still spends the funds, and
  [`recover`](wallets-and-portfolios.md#hw-recover) finds the portfolios again, from a server that tells
  the truth. Without the mnemonic, the funds are lost.
- **The mnemonic is in memory while a command runs.** `hw` cannot wipe it from
  there, so it protects its memory as a whole. It writes no core file when it
  crashes. On Linux, once `hw` has started, no other program of yours can read
  its memory or attach to it as a debugger. A program that runs already and
  watches for `hw`, such as a script that starts it, can still open its memory
  in the first milliseconds and read it later. The administrator of the
  computer can at any time. Type a mnemonic on an offline computer if you can.
- **The memory of `hw` can reach the disk.** A computer short of memory moves
  a part of it to its swap, where it stays after the command. A computer that
  hibernates writes all of it there. `hw` cannot keep its memory out of the
  swap. Where you type a mnemonic, use an encrypted swap, or none.
- **A secret is not shown, to its last line.** The terminal shows nothing
  that you type or paste from the first secret that `hw` asks for, until `hw`
  asks a question whose answer you must see, or ends. A long list of private
  keys pasted at once is hidden whole. When you stop `hw` at such a question
  with Ctrl-Z, the terminal shows what you type to the shell again, and `hw`
  hides it again when it continues.
- **A secret pasted with a line too many does not reach the shell.** A
  terminal gives the shell what a program did not read. The shell shows it,
  runs it as a command and keeps it in its history. A line pasted after a
  mnemonic would end there, and so would the last lines of a list of private
  keys. So a command that asked for a secret discards what is left of a
  paste once it has the secret, and again when it ends. A command that asks
  for no secret discards nothing: what you type while it works is for the
  shell.
- **A terminal that does not mark its pastes keeps a limit.** To know where
  a paste ends, `hw` asks the terminal to mark it (bracketed paste), as
  shells and editors do. It asks the terminal that you type the secret on,
  also when its errors go to a file or to another program, as in
  `hw sweep 2>&1 | tee log`. Nearly every terminal marks its pastes. One that
  does not gives no sign of the end, so `hw` discards what has come at that
  moment. The end of a long paste that comes later is then shown, and it
  answers the next question or reaches the shell. `hw` does not ask a
  terminal that the variable `TERM` names `dumb` or does not name: such a
  terminal would show the request, and it has the same limit. On such a
  terminal, give a long list of private keys in a file, with `--key-file`.
- **A terminal cuts a line at 4095 bytes.** It drops what you type or paste
  after them, up to the end of the line, and it does not say so. `hw` refuses
  a secret on a line that long, and reads nothing of it: 100 private keys
  pasted on one line would count as the first 77. Paste a list with a key on
  each line, or give its file with `--key-file`.
- **`send` and `sendall` ask for the mnemonic on the online computer.** They
  need the server, so they cannot run offline. A computer that was tampered
  with can steal a mnemonic typed on it. For funds in cold storage, pay in
  three steps and
  [sign on the offline computer](quick-start.md#signing-on-an-offline-computer).
- **`sweep` reads the private keys on the online computer.** It needs the
  server too. For keys that must stay offline, sweep in three steps:
  [`preparesweep`](sweeps.md#hw-preparesweep) with the addresses of the keys,
  [`signsweep`](sweeps.md#hw-signsweep) on the offline computer, and `broadcast`.
- **The mnemonic does not bring back your labels.** It brings back the funds,
  but not the descriptions and labels you typed. `hw` copies them, and the
  database, to `~/.hw/auto-backups` after each change
  ([Automatic backups](the-wallet.md#automatic-backups)). [`backup`](the-wallet.md#hw-backup) writes
  both to `~/.hw/user-backups`. Keep a copy of those directories on another
  disk too.
- **The database and the wallet files are private.** They hold no private key.
  But the public keys in them reveal every address and balance of your
  portfolios. `hw` makes `~/.hw` and the database readable by you alone
  when it creates them. A `~/.hw` that exists already keeps its permissions,
  and `hw` warns before every command while other users can open it
  ([Keep `~/.hw` on another disk](configuration.md#keep-hw-on-another-disk)).
- **An online computer can show a wrong address.** A computer that was
  tampered with can show an address of the attacker, and the payer then pays
  the attacker. [Check an address](quick-start.md#check-an-address-before-you-give-it-out)
  with `show` on the offline computer before you give it out.
- **The offline computer cannot tell where your change should go.** It
  generates no address and never syncs, so it does not know which addresses
  are in use. It refuses a file that names a path of no address, and an
  output past the index 1000000 of a chain. Below that, it signs a file whose
  change is further along the chain than a restored wallet looks. A computer
  that syncs the portfolio warns of
  [such an output](transaction-files.md#an-output-that-a-recovery-would-not-find). On the offline
  computer, read the path of the `Change` line before you type the mnemonic.
- **`hw` trusts what the server says about the chain.** It checks that the
  server answers about the addresses and transactions it asked about and no
  others, and that the counts agree. It refuses a best block at a height that no
  chain reaches, which would make a payment wait for a date, and a time that no
  block can have. But it cannot detect a payment that the server hides. So a
  payment that `hw` handed to the server is never called "not sent": when the
  server does not list it, it stays pending as sent, and
  [`deletetx`](transactions.md#hw-deletetx) warns that it may still be
  confirmed. That holds too when the request went and `hw` got no answer that
  it can read: the server may have taken the payment. A payment that the
  server stops listing later is pending again the same way. Do not pay again
  from other coins before you know. `hw` keeps the
  transaction that each coin comes from, and checks the coin against it, so a
  server cannot change what a coin is worth. `txs` and `show` give the fee that
  the server reports. But [`bumpfee`](payments.md#hw-bumpfee) counts the fee and
  the size of a stuck payment from the transaction itself, so a server cannot
  make you pay more to replace it. `hw` reads no answer of more than 64 MiB.
  `sync` stores the transactions a hundred at a time, and the fee rates keep two
  numbers for each transaction of a block, so a long history does not fill the
  memory. A server that lies can still make a sync hold the long lists of
  transactions and coins that it reports for each address. Such a server can
  also report used addresses without end. So when used addresses reach a
  thousand addresses past those that the wallet has on a chain of an account,
  `sync` and `recover` ask whether to keep looking. Below that, `hw`
  takes the word of the server: it generates each address that the server
  reports as used, and the next address and the next change come after them.
  When the report was false, they lie further along the chain than a wallet
  restored from the mnemonic looks. A payment there is under your keys, and a
  recovery with a larger [`gap`](configuration.md#configuration) finds it, up to
  1000 addresses. The fee rates of `low`, `median` and `high` are the word of
  the server too. `hw` shows the rate, asks above 100 satoshis per virtual byte,
  and with `--yes` does not take such a rate from the server. Every command asks
  the server whether it is healthy before anything else, once. `recover` asks
  the same after every 20 portfolios that the server reports as paid. `sync`
  also refuses a server whose chain is not the one of the last sync: one that is
  far behind the wallet, or that the configuration names by mistake. Before
  that, it refuses a server that says it has another network than the one `hw`
  asks it about. These checks catch a server that is wrong, and a server that
  lies can pass them. To trust no one else, use the
  [indexer](indexer.md#the-indexer) that `hw` runs on your computer, or run your
  own haskoin-store.
