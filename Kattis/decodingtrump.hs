import           Data.Array.Unboxed (UArray, array, (!))
import           Data.Char          (isAlpha, isUpper)

main :: IO ()
main = interact (map decode)

decode :: Char -> Char
decode x
    | isAlpha x && isUpper x = arr ! x
    | otherwise = x
  where
    arr :: UArray Char Char
    arr = array ('A','Z') (zip (drop 2 (cycle vowels)) vowels <> zip (drop 5 (cycle consonants)) consonants)

    vowels = "AEIOU"
    consonants = "BCDFGHJKLMNPQRSTVWXYZ"
