import           Control.Arrow ((>>>))
import           Data.Bool     (bool)
import           Data.List     (permutations)

main :: IO ()
main = getContents >>= (
            lines
        >>> permutations
        >>> any (zipWith elem "ICPC" >>> and)
        >>> bool 0 1
        >>> print
    )
