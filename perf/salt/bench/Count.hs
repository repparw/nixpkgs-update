{-# LANGUAGE OverloadedStrings #-}
import Control.Applicative (optional, many)
import Control.Arrow ((>>>))
import Data.List (sort)
import Data.Set (Set)
import Data.Text (Text)
import Data.Vector (Vector)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Vector as V
import Text.Parsec (parse)
import Text.Parser.Char
import Text.Parser.Combinators
import System.Environment (getArgs)
data Outpath = Outpath
  { mayName :: Maybe Text,
    storePath :: Text
  }
  deriving (Eq, Ord, Show)

data ResultLine = ResultLine
  { package :: Text,
    architecture :: Text,
    outpaths :: Vector Outpath
  }
  deriving (Eq, Ord, Show)

parseResults :: (CharParsing m) => m (Set ResultLine)
parseResults = S.fromList <$> parseResultLine `sepEndBy` newline

parseResultLine :: (CharParsing m) => m ResultLine
parseResultLine =
  ResultLine
    <$> (T.dropWhileEnd (== '.') <$> parseAttrpath)
    <*> parseArchitecture
    <* spaces
    <*> parseOutpaths

parseAttrpath :: (CharParsing m) => m Text
parseAttrpath = T.concat <$> many (try parseAttrpathPart)

parseAttrpathPart :: (CharParsing m) => m Text
parseAttrpathPart = T.snoc <$> (T.pack <$> many (noneOf ". ")) <*> char '.'

parseArchitecture :: (CharParsing m) => m Text
parseArchitecture = T.pack <$> many (noneOf " ")

parseOutpaths :: (CharParsing m) => m (Vector Outpath)
parseOutpaths = V.fromList <$> (parseOutpath `sepBy1` char ';')

parseOutpath :: (CharParsing m) => m Outpath
parseOutpath =
  Outpath
    <$> optional (try (T.pack <$> (many (noneOf "=\n") <* char '=')))
    <*> (T.pack <$> many (noneOf ";\n"))

packageRebuilds :: Set ResultLine -> Vector Text
packageRebuilds = S.toList >>> fmap package >>> sort >>> V.fromList >>> V.uniq

numPackageRebuilds :: Set ResultLine -> Int
numPackageRebuilds diff = V.length $ packageRebuilds diff

readSet p = do
    txt <- T.readFile p
    either (fail . show) pure (parse (parseResults <* eof) p txt)
main = do
    [a,b] <- getArgs
    old <- readSet a
    new <- readSet b
    let opDiff = S.difference old new
    print (S.size old,S.size new,S.size opDiff,numPackageRebuilds opDiff)
    print (packageRebuilds opDiff)
    let base :: String
        base =
            if numPackageRebuilds opDiff <= 500
              then
                let rebuilds = V.toList $ packageRebuilds opDiff
                 in if any (T.isInfixOf "nixosTests.simple-container") rebuilds
                      || any (T.isInfixOf "nixosTests.simple-vm") rebuilds
                      then "staging-nixos"
                      else "master"
              else "staging"
    putStrLn base
