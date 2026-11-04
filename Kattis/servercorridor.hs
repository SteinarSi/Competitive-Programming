{-# LANGUAGE LambdaCase #-}

import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C

main :: IO ()
main = C.getLine
    >> C.getLine
    >>= (C.foldl' (\(p2,p1) -> \case
        '0' -> (max p2 p1, max p2 p1)
        '1' -> (p1, max (p2+1) p1)
        '2' -> (minBound :: Int, p2)
        ) (0,0) >>> snd >>> print)
