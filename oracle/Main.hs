{-# LANGUAGE OverloadedStrings #-}
import qualified Old
import qualified New
import qualified Data.Vector as V
import qualified Data.Set as S
import qualified Data.Text as T
import Control.Monad (replicateM, forM_)
import Text.Parsec (parse)
render (Old.Outpath name path) = maybe "" (<> "=") name <> path
convert (Old.ResultLine pkg arch outs) = New.ResultLine pkg arch (T.intercalate ";" (map render (V.toList outs)))
check t = case parse Old.parseResults "" t of
  Left err -> error (show (t,err))
  Right rows -> let ref=S.map convert rows; new=New.parseResults t in if ref==new then pure () else error (show (t,ref,new))
main = do
  let alpha = "x. ;=\t\n\r\0é\x2003" :: String
  forM_ [0..5] $ \n -> do
     mapM_ (check . T.pack) (replicateM n alpha)
     print (n,length alpha ^ n)
  let spaces=" \f\v\x85\xa0\x1680\x2007\x2028\x2029\x202f\x205f\x3000\xfeff" :: String
  mapM_ (\c -> check ("foo..bar " <> T.singleton c <> "doc=a;b;c=;\n\tx.ё  z\n")) spaces
