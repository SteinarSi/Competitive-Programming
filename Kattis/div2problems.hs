import           Control.Arrow         ((>>>))
import qualified Data.ByteString.Char8 as C
import           Data.Char             (isAlpha)
import           Data.Function         ((&))
import           Data.Functor          ((<&>))
import qualified Data.Set              as S

main :: IO ()
main = do
    judges:problems <- C.getContents <&> (C.lines >>> filter (C.head >>> isAlpha) >>> map C.words)
    zip [1..] problems
        & filter (snd >>> all (`S.notMember` S.fromList judges))
        & map (fst >>> show)
        & unwords
        & putStrLn
