{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The answers about tags: the tags and what uses each one, and what
-- renametag and deletetag did.
module Haskoin.Wallet.Cli.PrettyPrinter.Tag
  ( recordShownTags,
    tagUsesDoc,
    locksCoinsWords,
    tagLines,
    tagRenamedDoc,
    tagMergedDoc,
    tagDeletedDoc,
  )
where

import Data.List (intercalate)
import Data.String.Conversions (cs)
import qualified Data.Text as Text
import Haskoin.Wallet.Cli.PrettyPrinter.Base (cellsLine, commaList, counted, endingWith, flow, leftCell, plainCell, proseIn, styled, tagWord, text, wordsOf)
import Haskoin.Wallet.Cli.PrettyPrinter.CommandLine (hwLine, metavarWord)
import Haskoin.Wallet.Cli.Style
import Haskoin.Wallet.Database.Tag (TagUse (..))
import Haskoin.Wallet.Tags (ShownTag (..), Tag, colorName, tagText)
import Haskoin.Wallet.WalletFile (FileTag (..), recordFileTags)
import Haskoin.Wallet.WalletFile.Bip329 (Record (..))
import Numeric.Natural (Natural)
import Prettyprinter (Doc, indent, vcat)

-- | The tags a record of a file gives, those that are tags, each with
-- the colour the record names for it: what show shows of a file, before
-- the wallet takes anything of it
recordShownTags :: Record -> [ShownTag]
recordShownTags r = fileTag <$> recordFileTags r

-- | The tags of the database, as tags lists them: each on a line, in its
-- colour, then the name of that colour, then how many addresses and
-- transactions have it. The names are padded to the longest, so that the
-- columns line up. A tag nothing has says so: the user may want to
-- delete it. The name of the colour is there for a screen without
-- colours, and for the user who wants to give another tag the same one.
-- A tag that locks its coins says so last, in the colour of what waits,
-- as coins shows a locked coin: it is why a payment leaves those coins.
tagUsesDoc :: [TagUse] -> Doc Style
tagUsesDoc [] =
  vcat
    [ "There are no tags.",
      flow (wordsOf "To put one on an address or a transaction, run:" <> [hwLine "tag" [metavarWord "ADDRESS|TXID|PATH", metavarWord "TAG"]])
    ]
tagUsesDoc uses =
  vcat . tagLines $
    [ (use.tagUseTag, usesItems use.tagUseAddresses use.tagUseTxs use.tagUseContacts <> [locksCoinsWords | use.tagUseLocksCoins])
      | use <- uses
    ]

-- | That a tag locks its coins, in the colour of what waits
locksCoinsWords :: Doc Style
locksCoinsWords = styled Waiting "locks its coins"

-- | A line for each tag: the tag in its colour, the name of that colour,
-- then what is said of the tag, with commas between. The names and the
-- colours are padded to the longest, so that the columns line up. A line
-- ends at its last word: nothing pads a tag that has no more to say.
tagLines :: [(ShownTag, [Doc Style])] -> [Doc Style]
tagLines tags = tagLine <$> tags
  where
    nameWidth = maximum (0 : [Text.length (tagText (shownTag tag)) | (tag, _) <- tags])
    colorWidth = maximum (0 : [Text.length (colorText tag) | (tag, _) <- tags])
    colorText tag = maybe "" colorName (shownTagColor tag)
    tagLine (tag, said) =
      let name = tagText (shownTag tag)
          color = colorText tag
       in cellsLine $
            [leftCell nameWidth (cs name) (tagWord tag)]
              <> [leftCell colorWidth (cs color) (styled Muted (cs color)) | colorWidth > 0, not (null said) || not (Text.null color)]
              <> [plainCell (commaList said) | not (null said)]

-- | How many addresses, transactions and contacts of the address book
-- have a tag, in words: "2 addresses, 1 transaction, 1 contact", or that
-- nothing has it
usesItems :: Natural -> Natural -> Natural -> [Doc Style]
usesItems 0 0 0 = [styled Muted "not used"]
usesItems addresses txs contacts = text <$> usesParts addresses txs contacts

-- | The counts of 'usesItems', as the text of a sentence
usesParts :: Natural -> Natural -> Natural -> [String]
usesParts addresses txs contacts =
  [counted addresses "address" "addresses" | addresses > 0]
    <> [counted txs "transaction" "transactions" | txs > 0]
    <> [counted contacts "contact" "contacts" | contacts > 0]

-- | What renametag did: the name the tag had and the name it has now,
-- in its colour, then what has it. The second line is there for the user
-- to check that the right tag was renamed: a tag on twelve addresses is
-- not the one typed by mistake yesterday.
tagRenamedDoc :: Tag -> TagUse -> Doc Style
tagRenamedDoc old use =
  vcat
    [ flow (wordsOf "Renamed the tag" <> [text (cs (tagText old))] <> wordsOf "to" <> [tagWord use.tagUseTag]),
      indent 2 (nowOnLine use)
    ]

-- | What renametag --merge did: the tag that is gone, and the tag it was
-- merged into, in its colour, then what has that tag now. The counts are
-- those of the two tags together, a thing that had both counted once.
tagMergedDoc :: Tag -> TagUse -> Doc Style
tagMergedDoc old use =
  vcat
    [ flow (wordsOf "Merged the tag" <> [text (cs (tagText old))] <> wordsOf "into" <> [tagWord use.tagUseTag]),
      indent 2 (nowOnLine use)
    ]

-- | What has a tag now, as a sentence under what was done to the tag,
-- which also says when the tag locks its coins: a merge may have made
-- it do so
nowOnLine :: TagUse -> Doc Style
nowOnLine use
  | use.tagUseLocksCoins = flow (endingWith "," held <> wordsOf "and it" <> [proseIn Waiting "locks its coins"])
  | otherwise = flow held
  where
    held = case (use.tagUseAddresses, use.tagUseTxs, use.tagUseContacts) of
      (0, 0, 0) -> wordsOf "Nothing has it"
      _ -> wordsOf ("It is on " <> intercalate ", " (usesParts use.tagUseAddresses use.tagUseTxs use.tagUseContacts))

-- | What deletetag did: the tag it deleted, and what had it. Its colour
-- and its lock are left out: the tag is gone.
tagDeletedDoc :: TagUse -> Doc Style
tagDeletedDoc use =
  vcat
    [ flow (wordsOf "Deleted the tag" <> [text (cs (tagText (shownTag use.tagUseTag)))]),
      indent 2 . flow $ case (use.tagUseAddresses, use.tagUseTxs, use.tagUseContacts) of
        (0, 0, 0) -> wordsOf "Nothing had it"
        _ -> wordsOf ("It was on " <> intercalate ", " (usesParts use.tagUseAddresses use.tagUseTxs use.tagUseContacts))
    ]
