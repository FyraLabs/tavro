{-# LANGUAGE TemplateHaskell #-}

module Tavro.Required
  ( requiredKeysOf,
    requiredKeysIn,
    readRequiredKeys,
  )
where

import Data.ByteString qualified as BS
import Data.FileEmbed (bsToExp)
import Data.List (isSuffixOf, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Language.Haskell.TH (Exp, Q, runIO)
import Language.Haskell.TH.Syntax (addDependentFile)
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Tavro.Match (compileMatcher, matcherRequired)
import Tavro.Template (parseTemplate)
import Tavro.Text (decodeLenient, prepareTemplate)

requiredKeysOf :: BS.ByteString -> [Text]
requiredKeysOf = matcherRequired . compileMatcher . parseTemplate . prepareTemplate . decodeLenient

requiredKeysIn :: FilePath -> Q Exp
requiredKeysIn dir = do
  names <- runIO (sort . filter (".template.txt" `isSuffixOf`) <$> listDirectory dir)
  mapM_ (addDependentFile . (dir </>)) names
  rows <- runIO (mapM (\n -> T.unwords . (T.pack n :) . requiredKeysOf <$> BS.readFile (dir </> n)) names)
  bsToExp (TE.encodeUtf8 (T.unlines rows))

readRequiredKeys :: BS.ByteString -> [(FilePath, [Text])]
readRequiredKeys blob =
  [(T.unpack name, keys) | row <- T.lines (TE.decodeUtf8 blob), name : keys <- [T.words row]]
