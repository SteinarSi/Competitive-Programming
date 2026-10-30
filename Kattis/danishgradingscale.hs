import           Control.Arrow   ((>>>))
import           Data.Function   ((&))
import           Data.List       (isInfixOf, sortOn)
import qualified Data.Map.Strict as M

main :: IO ()
main = interact (lines >>> drop 1 >>> tampering >>> unlines)

tampering :: [String] -> [String]
tampering xss = case tamperable of
    (xs,0):_     -> xss
    ('-':xs,_):_ -> tampering (replace xs ('-':'0':xs) xss)
    (xs,_):_     -> tampering (replace xs ('0':xs) xss)
  where
    tamperable = xss
        & map (\xs -> (xs,length (filter (\y -> y /= xs && xs `isInfixOf` y && read @Int y > read xs) xss)))
        & sortOn (snd >>> negate)

replace :: Eq a => a -> a -> [a] -> [a]
replace _ _ [] = error "bruh"
replace a b (x:xs)
    | a == x    = b : xs
    | otherwise = x : replace a b xs
