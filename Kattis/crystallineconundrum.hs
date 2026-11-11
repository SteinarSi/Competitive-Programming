import           Control.Arrow         ((>>>))
import           Control.Monad.ST      (ST, runST)
import           Data.Array.ST         (STUArray, newArray, readArray,
                                        writeArray)
import           Data.Array.Unboxed    (UArray, assocs, listArray, (!))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    rc:xs <- C.lines <$> C.getContents

    let [r,c] = map readInt (C.words rc)
        rng = ((1, 1), (r,c))

        grid :: UArray (Int,Int) Bool
        grid = listArray rng (concatMap (C.unpack >>> map (=='*')) xs)

        count :: STUArray s Int Bool -> STUArray s Int Bool -> Int -> [(Int,Int)] -> ST s Int
        count rows cols ret []         = pure ret
        count rows cols ret ((y,x):xs) = do
            r' <- readArray rows y
            c' <- readArray cols x
            ret' <- if (not r' && x < c && grid ! (y,x+1)) || (not c' && y < r && grid ! (y+1,x))
                then pure ret
                else do
                    writeArray rows y True
                    writeArray cols x True
                    pure (ret+1)
            count rows cols ret' xs

    print $ runST $ do
        rows <- newArray (1,r) False
        cols <- newArray (1,c) False
        count rows cols 0 [p | (p,True) <- assocs grid]

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
