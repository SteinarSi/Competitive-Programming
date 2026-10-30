import           Control.Arrow         ((>>>))
import           Data.Array.Unboxed    (Array, UArray, listArray, range, (!))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    n:xs <- C.getContents <&> (C.words >>> map readInt)

    let
        shots :: UArray Int Int
        shots = listArray (1,n) xs

        dp :: Array (Int,Int) Int
        dp = listArray rng (map f (range rng))
          where
            rng = ((1,1),(n,n))

            f :: (Int,Int) -> Int
            f (i,j) = case compare i j of
                GT -> error "bruh"
                EQ -> shots ! i
                LT | i+1 == j  -> min (shots ! i) (shots ! j)
                   | otherwise -> min (shots ! i + max (dp ! (i+2,j)) (dp ! (i+1,j-1))) (shots ! j + max (dp ! (i+1,j-1)) (dp ! (i,j-2)))

    print (dp ! (1,n))

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
