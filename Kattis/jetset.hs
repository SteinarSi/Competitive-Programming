import           Control.Arrow    ((>>>))
import           Control.Monad.ST (ST, runST)
import           Data.Array.Base  (STUArray, getAssocs, newArray, writeArray)
import           Data.Functor     ((<&>))
import           Data.List        (find)

main :: IO ()
main = do
    xs <- getContents <&> (lines >>> drop 1 >>> map (words >>> map read))

    let l:lons = map (last >>> (180+) >>> (*2)) xs
        trips = zip (l:lons) (lons <> [l])

    putStrLn $ if any (\[lat,_] -> lat == 90 || lat == -90) xs || any (\(f,t) -> abs (f-t) == 360) trips
        then "yes"
        else runST $ do
            visited <- newArray (0,719) False :: ST s (STUArray s Int Bool)
            mapM_ (range >>> mapM_ (flip (writeArray visited) True)) trips
            getAssocs visited <&> (find (snd >>> not) >>> maybe "yes" (\(v,_) -> "no " <> show (fromIntegral v / 2 - 180)))

range :: (Int, Int) -> [Int]
range (from,to)
    | from > to = range (to,from)
    | to-from <= from + 720 - to = [from..to]
    | otherwise = [to..719] <> [0..from]
