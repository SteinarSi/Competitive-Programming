import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Functor          ((<&>))
import           Data.List             (partition, sort)
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    n:xs' <- C.getContents <&> (C.words >>> map readInt)
    let xs = zipWith subtract [0..] xs'
        d = minimum xs
        (eq,gt) = partition (<=d) xs
        best = sum (map (subtract d >>> abs) xs)
    print (tune best best (0,length eq,length gt) d (sort gt))

tune :: Int -> Int -> (Int,Int,Int) -> Int -> [Int] -> Int
tune best curr (back,on,front) d [] = min best curr
tune best curr (back,on,front) d xs
    | curr' > best = best
    | otherwise = tune (min best curr') curr' (back',on',front') (d+1) zs
  where
    (ys,zs) = span (==d+1) xs
    on' = length ys
    back' = back + on
    front' = front - on'
    curr' = curr + back' - front

takeWhileNotWorse :: [Int] -> Int
takeWhileNotWorse [] = maxBound
takeWhileNotWorse [x] = x
takeWhileNotWorse (x:y:xs)
    | y <= x = takeWhileNotWorse (y:xs)
    | otherwise = x

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
