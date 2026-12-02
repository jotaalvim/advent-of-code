import Data.List
import Data.Map (Map)
import qualified Data.Map as Map
newT l = (x1*x2*x3, x4*x5*x6) where (x1:x2:x3:h) = l;(x4:x5:x6:h2) = reverse l
main = do
    input <- map read . lines <$> readFile "i"
    print $  newT . map fst . sortOn snd . Map.toList . foldl (\d x -> Map.insertWith (+) x 1 d ) Map.empty $ input
