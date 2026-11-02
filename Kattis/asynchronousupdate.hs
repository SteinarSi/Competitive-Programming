import           Data.Function ((&))

main :: IO ()
main = do
    d <- read <$> getLine
    [0,10..1000]
        & map (\t -> t `mod` d)
        & maximum
        & print
