{-# LANGUAGE OverloadedStrings #-}

import           Control.Arrow         ((>>>))
import           Data.Array.Base       (assocs)
import           Data.Array.ST         (modifyArray, newArray, runSTUArray)
import qualified Data.ByteString.Char8 as C
import           Data.Char             (chr, ord)
import           Data.Function         ((&))
import           Data.List             (sortOn)

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> map solve
        >>> C.unlines
        >>> C.putStr
    )

solve :: C.ByteString -> C.ByteString
solve xs = case cnt of
        (a,c1):(_,c2):_ | c1 > c2 -> let d = (ord a - ord 'E') `mod` 26
                                      in C.pack (show d) <> " " <> C.map (\x -> if x == ' ' then x else chr ((ord x - ord 'A' - d) `mod` 26 + ord 'A')) xs
        _                         -> "NOT POSSIBLE"
  where
    cnt = (runSTUArray $ do
        ret <- newArray ('A','Z') (0::Int)
        C.foldr (\x -> ((if x /= ' ' then modifyArray ret x succ else pure ()) >>)) (pure ()) xs
        pure ret)
        & assocs
        & sortOn (snd >>> negate)

