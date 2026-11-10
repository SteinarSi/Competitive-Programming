import           Control.Arrow ((>>>))
import           Data.Functor  ((<&>))

main :: IO ()
main = do
    n:xs <- getLine <&> (words >>> map read)

    let [a,b,c] = map pred xs

        cost x = maximum [costFromTo a b, costFromTo a c, costFromTo b c]
          where
            costFromTo p q = min (distance (p+x) q) (distance (p-x) q)

        distance :: Int -> Int -> Int
        distance p q
            | p < 0 || n <= p = distance (p `mod` n) q
            | p < q = min (q-p) (n+p-q)
            | otherwise = min (p-q) (n+q-p)

        dists = [distance a b, distance a c, distance b c]
        mini = minimum dists
        maxi = maximum dists
        mid = (mini + maxi) `div` 2

        lower = takeWhileNotWorse (map cost [mid,mid-1..mini])
        upper = takeWhileNotWorse (map cost [mid..maxi])

    print (min lower upper)

takeWhileNotWorse :: [Int] -> Int
takeWhileNotWorse [] = maxBound
takeWhileNotWorse [x] = x
takeWhileNotWorse (x:y:xs)
    | y <= x = takeWhileNotWorse (y:xs)
    | otherwise = x
