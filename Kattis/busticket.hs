import           Control.Arrow         ((>>>))
import           Data.Array.Unboxed    (Array, UArray, listArray, (!))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    s:p:m:n:xs <- C.getContents <&> (C.words >>> map readInt)

    let
        skips :: UArray Int Int
        skips = listArray (0,n-1) (skip xs (zip [0..] xs))
          where
            skip :: [Int] -> [(Int,Int)] -> [Int]
            skip ps [] = map (const n) ps
            skip (p:ps) ((i,q):qs)
                | q - p < m = skip (p:ps) qs
                | otherwise = i : skip ps ((i,q):qs)

        dp :: Array Int Int
        dp = listArray (0,n) (map f [0..n])
          where
            f x
                | x == n = 0
                | otherwise = min (s + dp ! (x+1)) (p + dp ! (skips ! x))

    print (dp ! 0)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
