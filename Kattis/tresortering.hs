import           Control.Arrow ((>>>))
import           Data.List     (sort)

main :: IO ()
main = interact (words >>> map (read @Int) >>> sort >>> map show >>> unwords)
