import           Control.Arrow ((>>>))
import           Data.Array    (Array, listArray, range, (!))
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    [n,m] <- getLine <&> (words >>> map read)

    let rng = ((1,1),(n,m))
        winnable :: Array (Int,Int) Bool
        winnable = listArray rng (map f (range rng))

        f :: (Int,Int) -> Bool
        f (1,1) = False
        f (i,j) = any (\k -> not (winnable ! (k,j)) && not (winnable ! (i-k,j))) [1..i-1]
               || any (\k -> not (winnable ! (i,k)) && not (winnable ! (i,j-k))) [1..j-1]

    putStrLn $ if winnable ! (n,m)
        then "A"
        else "B"
