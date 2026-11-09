import           Control.Arrow ((>>>))
import           Control.Monad (zipWithM_)
import           Data.Array    (Array, listArray, (!))
import           Data.Array.ST (newArray, readArray, runSTArray, writeArray)
import           Data.Function (on)
import           Data.List     (maximumBy, sort)
import           Data.Maybe    (fromJust)

main :: IO ()
main = do
    x:xs <- contract <$> getLine

    let order = runSTArray $ do
            prev <- newArray ('A','Z') Nothing
            zipWithM_ (\x y -> do
                px <- readArray prev x
                py <- readArray prev y
                case (px,py) of
                    (Nothing,Nothing)        -> writeArray prev x (Just y)
                    (Just px', _) | px' /= y -> writeArray prev y (Just x)
                    (_, Just py') | py' /= x -> writeArray prev x (Just y)
                    _                        -> pure ()
                ) (x:xs) xs
            pure prev

        lowest :: Char -> Char
        lowest c = maybe c lowest (order ! c)

        highest :: Char
        highest = maximumBy (compare `on` (len!)) (x:xs)

        len :: Array Char Int
        len = listArray ('A','Z') (map ((order!) >>> maybe 0 ((len!) >>> succ)) ['A'..'Z'])

    putStrLn (sort (contract [lowest x, highest]))

contract :: [Char] -> [Char]
contract (x:y:xs)
    | x == y = contract (y:xs)
    | otherwise = x : contract (y:xs)
contract xs = xs
