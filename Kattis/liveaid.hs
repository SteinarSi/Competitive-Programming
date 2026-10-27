import           Control.Arrow         ((>>>))
import           Data.Array.Unboxed    (Array, UArray, listArray, (!))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.List             (sortOn)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    [n]:is <- C.getContents <&> (C.lines >>> map (C.words >>> map readInt))

    let
        sorted = sortOn (\[s,e,_] -> (e,s)) is

        end :: UArray Int Int
        end = listArray (1,n) (map (!!1) sorted)

        dp :: Array Int Int
        dp = listArray (0,n) (0 : map f (zip [1..] sorted))

        f :: (Int,[Int]) -> Int
        f (i,[s,e,a]) = max (a + dp ! bin 0 i) (dp ! (i-1))
          where
            bin lo hi
                | lo+1>=hi = lo
                | end ! mi > s = bin lo mi
                | otherwise = bin mi hi
              where
                mi = (lo + hi) `div` 2

    print (dp ! n)

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
