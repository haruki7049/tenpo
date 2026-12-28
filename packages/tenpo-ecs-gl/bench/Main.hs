-- | Benchmarks of the pure parts of text drawing: the layout of a string, the
-- packing of glyph bitmaps into an atlas, and the atlas bytes. The GL calls
-- need a context and are not measured. Run with @cabal bench tenpo-ecs-gl@.
module Main (main) where

import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Tenpo.ECS.GL.Font (GlyphInfo (GlyphInfo), composeAtlas)
import Tenpo.ECS.GL.Font.Atlas (packShelves)
import Tenpo.ECS.GL.Text (PlacedGlyph (PlacedGlyph), layoutText, textAdvance)
import Test.Tasty.Bench (bench, bgroup, defaultMain, nf, whnf)

-- | Every glyph is 6 wide and 8 high, except the space, which has no pixels.
glyphOf :: Char -> GlyphInfo
glyphOf ' ' = GlyphInfo 8 0 0 0 0 0 0
glyphOf _ = GlyphInfo 8 1 7 6 8 0 0

-- | A string of the given length.
textOf :: Int -> String
textOf n = take n (cycle "tenpo score 12345 ")

-- | The sum of the positions, so that every placed glyph is evaluated.
placedSum :: [PlacedGlyph] -> Float
placedSum = sum . map (\(PlacedGlyph x y _) -> x + y)

-- | The sizes of the bitmaps of 95 glyphs, as in printable ASCII.
glyphSizes :: [(Char, (Int, Int))]
glyphSizes = [(c, (4 + k `mod` 9, 6 + k `mod` 11)) | (k, c) <- zip [0 ..] ['!' .. '~']]

-- | 95 bitmaps placed in a row of a 512 by 512 atlas, with their pixels.
atlasGlyphs :: [(GlyphInfo, B.ByteString)]
atlasGlyphs =
  [ (GlyphInfo 8 1 7 w h (k * 5 `mod` 480) ((k * 7) `mod` 480), B.replicate (w * h) 255)
  | (k, (_, (w, h))) <- zip [0 ..] glyphSizes
  ]

main :: IO ()
main =
  defaultMain
    [ bgroup "layoutText" [bench (show n ++ " characters") (whnf (placedSum . layoutText glyphOf) (textOf n)) | n <- [10, 100, 1000]],
      bgroup "textAdvance" [bench (show n ++ " characters") (whnf (textAdvance glyphOf) (textOf n)) | n <- [10, 100, 1000]],
      bench "packShelves, 95 glyphs into 512 pixels" $
        whnf (maybe 0 (\(h, positions) -> h + Map.size positions) . packShelves 512) glyphSizes,
      bench "composeAtlas, 95 glyphs into 512 by 512" $
        nf (composeAtlas 512 512) atlasGlyphs
    ]
