import           Control.Arrow      (first, (***), (>>>))
import           Data.Array.ST      (modifyArray, newArray, runSTUArray)
import           Data.Array.Unboxed (array, assocs, (!))
import           Data.Char          (chr, ord)
import           Data.Function      ((&))

main :: IO ()
main = do
    xs <- getLine
    n <- read <$> getLine
    let (q,r) = quotRem n 26
    (runSTUArray $ do
            ret <- newArray ('a','z') (0::Int)
            mapM_ (flip (modifyArray ret) succ) xs
            pure ret)
        & iterate (assocs >>> map (first (ord >>> subtract (ord 'a') >>> pred >>> (`mod` 26) >>> (+ord 'a') >>> chr)) >>> array ('a','z'))
        & take 26
        & map (! 'r')
        & splitAt r
        & (map (*(q+1)) >>> sum) *** (map (*q) >>> sum)
        & uncurry (+)
        & print
