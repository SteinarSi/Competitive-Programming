import           Text.Printf (printf)

main :: IO ()
main = do
    [h1,h2,_,m1,m2] <- getLine
    let end = 60 * read @Int [h1,h2] + read [m1,m2]
    m <- read <$> getLine
    n <- read <$> getLine
    let (h',m') = quotRem ((end - m * n) `mod` (24*60)) 60
    printf "%.2d:%.2d\n" h' m'
