-- | How two versions compare, as upstream orders them for
-- @builtins.compareVersions@.
--
-- A version is read as components, runs of digits, runs of ASCII letters
-- and any other byte alone, which dots and dashes separate, and the first
-- components that differ order the two.
module Nix.Version
  ( compareVersions,
    isVersionAlpha,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit)
import Data.Int (Int64)

-- | Order two versions.  A version with more components than the other is
-- the later, @1.0.1@ after @1.0@, unless the first of them is @pre@: a
-- pre-release comes before its release, @1.0pre2@ before @1.0@.
compareVersions :: ByteString -> ByteString -> Ordering
compareVersions a b = compareVersionParts (splitVersionStr a) (splitVersionStr b)

compareVersionParts :: [ByteString] -> [ByteString] -> Ordering
compareVersionParts [] [] = EQ
-- When one version runs out, Nix pads the shorter side with an empty
-- component and keeps comparing - so "1.0" > "1.0pre" (empty sorts AFTER
-- "pre"), not "<" as a naive length comparison would give.
compareVersionParts [] (b : bs) = compareComponent "" b <> compareVersionParts [] bs
compareVersionParts (a : as) [] = compareComponent a "" <> compareVersionParts as []
compareVersionParts (a : as) (b : bs) = compareComponent a b <> compareVersionParts as bs

-- | Byte-level alpha classification, as upstream (C @isalpha@ over
-- bytes): a non-ASCII letter is a separator, never an alphabetic
-- component.  Digits need no counterpart - 'isDigit' is @0-9@ only.
isVersionAlpha :: Char -> Bool
isVersionAlpha c = isAsciiLower c || isAsciiUpper c

compareComponent :: ByteString -> ByteString -> Ordering
compareComponent a b
  | a == b = EQ
  | allDigits a && allDigits b = compare (readInt a) (readInt b)
  -- "pre" sorts before everything else (Nix pre-release convention)
  | a == "pre" = LT
  | b == "pre" = GT
  | a == "" = LT
  | b == "" = GT
  -- Alphabetic components sort before numeric in Nix
  | isAlphaComp a && allDigits b = LT
  | allDigits a && isAlphaComp b = GT
  | otherwise = compare a b
  where
    allDigits t = not (BS.null t) && BC.all isDigit t
    isAlphaComp t = case BC.uncons t of
      Just (c, _) -> isVersionAlpha c
      Nothing -> False
    readInt :: ByteString -> Int64
    readInt = BC.foldl' (\acc c -> acc * 10 + fromIntegral (digitToInt c)) (0 :: Int64)

splitVersionStr :: ByteString -> [ByteString]
splitVersionStr t
  | BS.null t = []
  | otherwise =
      let (component, rest) = spanComponent t
       in component : splitVersionAfterComponent rest

splitVersionAfterComponent :: ByteString -> [ByteString]
splitVersionAfterComponent t = case BC.uncons t of
  Nothing -> []
  -- '.' and '-' are both component separators in Nix's version grammar, so a
  -- '-' is skipped, not emitted as a one-character component.
  Just (sep, rest) | sep == '.' || sep == '-' -> splitVersionStr rest
  Just _ -> splitVersionStr t

spanComponent :: ByteString -> (ByteString, ByteString)
spanComponent t = case BC.uncons t of
  Nothing -> ("", "")
  Just (c, rest)
    | isDigit c -> BC.span isDigit t
    | isVersionAlpha c -> BC.span isVersionAlpha t
    | otherwise -> (BS.take 1 t, rest)
