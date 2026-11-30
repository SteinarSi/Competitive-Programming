import           Control.Arrow         (first, second, (***), (>>>))
import           Control.Monad         (filterM)
import           Control.Monad.ST      (ST, runST)
import           Data.Array.ST         (STUArray, newArray, readArray,
                                        runSTUArray, writeArray)
import           Data.Array.Unboxed    (UArray, bounds, inRange, (!))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Maybe            (fromJust)

main :: IO ()
main = C.getContents >>= (
            C.words
        >>> map readInt
        >>> parse
        >>> map (solve >>> show)
        >>> unlines
        >>> putStr
    )

solve :: (Int, UArray (Int,Int) Bool, [(Int,Int)]) -> Int
solve (0,_,_) = 0
solve (t,grid,leaks) = runST $ do
    wet <- newArray rng False
    mapM_ (flip (writeArray wet) True) leaks
    spill wet 0 (t-1) leaks
  where
    rng = bounds grid

    spill :: STUArray s (Int,Int) Bool -> Int -> Int -> [(Int,Int)] -> ST s Int
    spill wet ret 0 curr = pure (ret + length curr)
    spill wet ret _ []   = pure ret
    spill wet ret r curr = curr
        & concatMap (\(x,y) -> [(x,y-1),(x+1,y),(x,y+1),(x-1,y)])
        & filter (inRange rng)
        & filter ((grid!) >>> not)
        & filterM (\v -> readArray wet v >>= \w -> if w then pure False else writeArray wet v True >> pure True)
        >>= (spill wet (ret + length curr) (r-1))

parse :: [Int] -> [(Int, UArray (Int,Int) Bool, [(Int,Int)])]
parse [] = []
parse [-1] = []
parse (x:y:t:l:w:xs) = (t, grid, leaks) : parse rest
  where
    (leaks,(walls,rest)) = splitAt (2*l) xs
        & (chunksOf 2 >>> map (\[a,b] -> (a,b)))
            ***
          (splitAt (4*w) >>> first wall)

    wall :: [Int] -> [(Int,Int)]
    wall []               = []
    wall (x1:y1:x2:y2:ys)
        | (x1,y1) == (x2,y2) = (x1,y1) : wall ys
        | otherwise = (x1,y1) : wall ((x1 + signum (x2-x1)):(y1 + signum (y2-y1)) : x2 : y2 : ys)

    grid = runSTUArray $ do
        ret <- newArray ((1,1),(x,y)) False
        mapM_ (flip (writeArray ret) True) walls
        pure ret

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf k xs = splitAt k xs
    & second (chunksOf k)
    & uncurry (:)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
