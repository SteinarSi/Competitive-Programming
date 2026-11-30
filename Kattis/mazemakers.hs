{-# LANGUAGE MultiWayIf        #-}
{-# LANGUAGE OverloadedStrings #-}

import           Control.Arrow         ((>>>))
import           Control.Monad.ST      (ST, runST)
import           Data.Array.ST         (STUArray, getElems, newArray, readArray,
                                        writeArray)
import           Data.Array.Unboxed    (UArray, bounds, inRange, indices,
                                        listArray, (!))
import           Data.Bits             (testBit)
import qualified Data.ByteString.Char8 as C
import           Data.Char             (digitToInt)
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = C.interact (
            C.words
        >>> parse
        >>> map solve
        >>> C.unlines
    )

solve :: UArray (Int,Int) Int -> C.ByteString
solve grid = runST $ do
    seen <- newArray rng False
    multiple <- search seen (-1,-1) s
    possible <- readArray seen t
    reachable <- getElems seen <&> and
    pure $ if
        | not possible  -> "NO SOLUTION"
        | not reachable -> "UNREACHABLE CELL"
        | multiple      -> "MULTIPLE PATHS"
        | otherwise     -> "MAZE OK"
  where
    [s,t] = indices grid
        & filter (neighbours >>> any (inRange rng >>> not))
    rng = bounds grid

    search :: STUArray s (Int,Int) Bool -> (Int,Int) -> (Int,Int) -> ST s Bool
    search seen prev curr = do
        s <- readArray seen curr
        if s
            then pure True
            else do
                writeArray seen curr True
                neighbours curr
                    & filter (/=prev)
                    & filter (inRange rng)
                    & mapM (search seen curr)
                    <&> or

    neighbours :: (Int,Int) -> [(Int,Int)]
    neighbours (x,y) = [(x,y-1),(x+1,y),(x,y+1),(x-1,y)]
        & zip [0..]
        & filter (fst >>> testBit (grid ! (x,y)) >>> not)
        & map snd

parse :: [C.ByteString] -> [UArray (Int,Int) Int]
parse [] = []
parse [_,_] = []
parse (h:w:xs) = grid : parse zs
  where
    [y,x] = map readInt [h,w]
    (ys,zs) = splitAt y xs
    grid = listArray ((1,1),(y,x)) (concatMap (C.unpack >>> map digitToInt) ys)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
