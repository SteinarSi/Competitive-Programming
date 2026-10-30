import           Control.Arrow ((>>>))
import           Data.Function (on)
import           Data.Functor  ((<&>))
import           Data.List     (delete, elemIndex, minimumBy, sortOn)
import           Data.Maybe    (fromJust)

main :: IO ()
main = do
    alice <- getLine <&> (words >>> map read)
    bob@[b1,b2] <- getLine <&> (words >>> map read)

    let options = map (:[b2]) (flips b1) <> map (\f -> [b1,f]) (flips b2)
        cheat = minimumBy (compare `on` rank) (options)
        ret | compare (rank cheat) (rank alice) < compare (rank bob) (rank alice) = cheat
            | otherwise = bob

    putStrLn (unwords (map show ret))

flips :: Int -> [Int]
flips b = filter (\y -> b /= y && b+y /= 7) [1..6]

rank :: [Int] -> Int
rank = sortOn negate >>> (`elemIndex` rolls) >>> fromJust
  where
    rolls :: [[Int]]
    rolls = concat [
            [[2,1]],
            [ [i,i] | i <- [6,5..1] ],
            [ [i,j] | i <- [6,5..1], j <- [i-1,i-2..1] ]
        ]
