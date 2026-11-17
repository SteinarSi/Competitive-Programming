import           Control.Arrow ((>>>))
import           Data.Function ((&))
import           Data.List     (isPrefixOf, tails)

main :: IO ()
main = do
    m1:m2:ms <- words <$> getLine
    dna <- getLine

    let
        suspects :: String -> String -> [(String,String)]
        suspects _ "" = []
        suspects curr (x:xs)
            | m2 `isPrefixOf` (x:xs) && not (null curr) = (reverse curr, drop (length m2 - 1) xs) : suspects (x:curr) xs
            | otherwise = suspects (x:curr) xs

        substrings = tails dna
            & filter (isPrefixOf m1)
            & concatMap (drop (length m1) >>> suspects "")
            & filter (\(sub,ys) -> fst (foldl (\(r,zs) m -> (r && (sub<>m) `isPrefixOf` zs, drop (length (sub<>m)) zs)) (True,ys) ms))
            & map (fst >>> ("Equal substrings found: " <>))

    putStr $ case substrings of
        [] -> "Failed to find equal substrings between the markers.\n"
        _  -> unlines substrings
