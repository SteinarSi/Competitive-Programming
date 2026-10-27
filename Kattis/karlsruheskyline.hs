import           Control.Arrow ((>>>))
import           Data.Function ((&))
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    [n,a,b] <- getLine <&> (words >>> map read)

    solve n a b
        & maybe "no" (map show >>> unwords >>> ("yes\n" <>))
        & putStrLn

solve :: Int -> Int -> Int -> Maybe [Int]
solve n 1 1 = Nothing
solve n 1 b = solve n b 1 <&> reverse
solve n a b
    | (a-1) + (b-1) + 1 > n = Nothing
    | otherwise = Just ([n-a+1..n-1] <> [b..n-a] <> [n] <> [b-1,b-2..1])
