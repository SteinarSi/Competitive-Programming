{-# LANGUAGE OverloadedStrings #-}

import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import qualified Data.Map.Strict       as M

main :: IO ()
main = C.getContents >>= (
            C.lines
        >>> drop 1
        >>> map (C.words >>> parse)
        >>> M.fromListWith (\(a,b,c) (x,y,z) -> (a+x,b+y,c+z))
        >>> M.elems
        >>> solve False
        >>> maybe "impossible" show
        >>> putStrLn
    )

solve :: Bool -> [(Int,Int,Int)] -> Maybe Int
solve True []               = Just 1
solve False []              = Nothing
solve possible ((0,l,r):xs) = (max l r +) <$> solve (possible || (l > 0 && r > 0)) xs
solve possible ((a,0,0):xs) = succ <$> solve (possible || a >= 2) xs
solve possible ((a,l,r):xs) = (max l r +) <$> solve True xs

parse :: [C.ByteString] -> (C.ByteString, (Int,Int,Int))
parse [typ,fit,k] = (typ,) $ case fit of
    "any"   -> (n,0,0)
    "left"  -> (0,n,0)
    "right" -> (0,0,n)
  where
    Just (n,_) = C.readInt k
