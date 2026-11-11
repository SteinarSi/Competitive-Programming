import           Control.Arrow   ((>>>))
import qualified Data.Map.Strict as M

main :: IO ()
main = getContents >>= (words >>> drop 1 >>> map read >>> solve 1 M.empty >>> putStrLn)

solve :: Int -> M.Map [Int] Int -> [Int] -> String
solve day seen xs = case M.lookup xs seen of
    Nothing -> solve (1+day) (M.insert xs day seen) (next 0 xs)
    Just d  -> show d <> " " <> show day

next :: Int -> [Int] -> [Int]
next 0 []     = error "bruh"
next n []     = [n]
next n (1:xs) = next (n+1) xs
next n (x:xs) = x-1 : next (n+1) xs
