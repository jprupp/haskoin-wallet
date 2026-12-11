{-# LANGUAGE TemplateHaskell #-}

-- | The container images of the regtests ("Haskoin.Wallet.RegtestUtils"):
-- published images, pulled by their digest, as the table
-- @regtest\/images@ lists them. The nodes and Valkey are the test images
-- of haskoin-store, and the stores its regtest pod images, which hold the
-- haskoin-store program of its release.
--
-- The table is read into the test program when it is compiled
-- ('embedFile'), so the tests, which may run from any folder, need no file
-- to find. podman-test ("Test.Podman.Image") pulls an image the first time
-- a test needs it and keeps it; the digest makes it the same image on
-- every machine. haskoin-store reads its own table of images the same way.
module Haskoin.Wallet.RegtestImages
  ( regtestImages,
    publishedImage,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.List (isPrefixOf)
import Test.Podman (Image (..))

-- | @regtest\/images@: a line for each image, its name, tag, reference by
-- digest and content ID, after comments of @#@.
imagesFile :: ByteString
imagesFile = $(makeRelativeToProject "regtest/images" >>= embedFile)

-- | The images of @regtest\/images@: name, tag, reference by digest and
-- content ID.
regtestImages :: [(String, String, String, String)]
regtestImages =
  [ (name, tag, ref, content)
  | line <- lines (C8.unpack imagesFile),
    not ("#" `isPrefixOf` line),
    [name, tag, ref, content] <- [words line]
  ]

-- | The image of that name in @regtest\/images@, pulled by its digest. A
-- name that the table does not list once fails loudly.
publishedImage :: String -> Image
publishedImage name = case [ref | (listed, _, ref, _) <- regtestImages, listed == name] of
  [ref] -> Registry ref
  refs -> error ("regtest/images lists " <> show (length refs) <> " images named " <> name)
