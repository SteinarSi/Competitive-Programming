import           Control.Arrow ((&&&), (***), (>>>))
import           Data.Function ((&))
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    [n,k] <- getLine <&> (words >>> map read)
    [n-1,n-2..1]
        & cycle
        & drop (k-1)
        & splitAt (n `div` 2 - 1)
        & (n:) *** (take (n `div` 2) >>> reverse)
        & uncurry (zipWith (\y x -> show x <> "-" <> show y))
        & unlines
        & putStr
