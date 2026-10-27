import           Data.List (find)

main :: IO ()
main = do
    t <- read <$> getLine
    let Just b = find (\b -> t-b <= 60*6 || b >= 30 && t-b <= 9*60 || b >= 45 && t-b <= 10*60) [0..]
    print b
