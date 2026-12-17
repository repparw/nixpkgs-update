{-# LANGUAGE OverloadedStrings #-}
module New where
import qualified Data.Text as T
import qualified Data.Set as S
import Data.Text (Text)
import Data.Set (Set)
data ResultLine = ResultLine
  { package :: !Text,
    architecture :: !Text,
    outpaths :: !Text
  }
  deriving (Eq, Ord, Show)

parseResults :: Text -> Set ResultLine
parseResults = S.fromList . rows
  where
    rows input =
      let (attr, padded) = T.break (== ' ') input
          (prefix, arch) = T.breakOnEnd "." attr
          (paths, rest) = T.break (== '\n') (T.stripStart padded)
          row = ResultLine (T.dropWhileEnd (== '.') prefix) arch paths
       in row : case T.uncons rest of
            Nothing -> []
            Just (_, more) -> rows more
