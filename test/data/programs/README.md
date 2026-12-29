# Programs that stand in for real ones

Small scripts that `hw` runs in the tests: pagers, and a `bitcoind` that only
says its version. A test links the one it needs into its own home
(`linkProgram` in `test/Haskoin/Wallet/HwTestUtils.hs`), and each script keeps
what it saw in the `HOME` it runs with.

They are files here, and no test writes a program and then runs it. The tests
run at once in one process. A program that another test starts at that moment
inherits the new file, still open for writing, and Linux then refuses to run
it: "Text file busy".
