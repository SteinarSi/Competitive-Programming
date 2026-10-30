import           Data.List (isSubsequenceOf)

main :: IO ()
main = do
    xs <- getLine
    putStrLn $ if "67" `isSubsequenceOf` xs
        then "six seven"
        else "no"
