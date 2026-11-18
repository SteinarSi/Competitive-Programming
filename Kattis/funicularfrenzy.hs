import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import           Data.Maybe            (fromJust)

main :: IO ()
main = do
    n:c:xs <- C.getContents <&> (C.words >>> map readInt)

    let waits = scanl1 (\r x -> (max 0 (r-c) + x)) xs
            & map (`div` c)
            & flip zip [0..]
            & filter (uncurry (+) >>> (<n))

    putStrLn $ if null waits
        then "impossible"
        else show (snd (minimum waits))

readInt :: C.ByteString -> Int
readInt = C.readInt >>> fromJust >>> fst
