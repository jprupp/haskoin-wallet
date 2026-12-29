# The command line and its refusals

What covers the parser as a whole: how a command line is read, the refusal
of one that cannot be parsed, and the suggestions for a mistyped word. The
options of one command are in the note of its feature.

## A refusal

- A new sentence for a command line that cannot be parsed: add a constructor
  to `Refusal` (`Cli/Parser/Refusal.hs`), its sentence in `refusalSentence`
  and its case in `refusalOf`. optparse-applicative gives only the word it
  cannot place (`parseArguments`, `Cli/Parser/Run.hs`), never the reason.
- A line that parses, but that an option of the program makes wrong with the
  command typed: give a `LineFault` (`Lacks`, `Excludes`, `NotTaken`) in
  `lineFault` of `Program` (`Cli/Parser/Args.hs`), set in `Cli/Parser.hs`, as
  `eventsWithoutJson` and `inPortfolioFault`. `refusalOf` words `Unfit` of it.
- Comparing an option of a command with the `Usage` tree: take both from
  `items usage`. A row of `args.rows` differs from its `Item` once
  `optionGroup` gave it a subheading, so `==` between the two fails.
- A refusal in a test: `parsedLine` of `TestUtils.hs` gives its sentence, and
  reads the options of every command too. The suggestions are printed only
  by `hw`: pin them in `Workflow/CommandLineSpec.hs`.
- The value of an option is never refused as an option or as a command:
  `typedOptions` skips it. Nor is it a request for help, the version, a
  script or the pager off, nor a `--` that ends the options: `valueNext`,
  `splitAtCommand` and `optionWords` of `Run.hs` skip it before the parse.
  A new way to type a value goes in both readers.
