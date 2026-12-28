-- | Benchmarks of the pure parts of text drawing: the layout of a string, the
-- packing of glyph bitmaps into an atlas, and the atlas bytes. They also
-- measure the ECS side of a frame: the queries that find what to draw, the
-- global transform of each entity, and the update of moving entities. The GL
-- calls need a context and are not measured. Run with @cabal bench tenpo-ecs-gl@.
module Main (main) where

import Control.DeepSeq (NFData (rnf), rwhnf)
import Control.Monad (foldM, replicateM)
import Control.Monad.IO.Class (MonadIO)
import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Data.Vector qualified as V
import Tenpo.ECS
  ( Access,
    Component,
    EntityID,
    Parent (Parent),
    Query,
    bundle,
    entity,
    query,
    queryMapWith_,
    runAccess,
    runQuery,
    spawn,
    system,
  )
import Tenpo.ECS.GL.D2.Shape (Rectangle (Rectangle), rectangleVertices)
import Tenpo.ECS.GL.Font (GlyphInfo (GlyphInfo), composeAtlas)
import Tenpo.ECS.GL.Font.Atlas (packShelves)
import Tenpo.ECS.GL.Material (Material, color)
import Tenpo.ECS.GL.Text (PlacedGlyph (PlacedGlyph), layoutText, textAdvance)
import Tenpo.ECS.Transform (Transform (transformTranslation), Transform2D, V2 (V2), globalTransform2D, transform2d)
import Tenpo.ECS.World.Internal (World, newWorld)
import Test.Tasty.Bench (bench, bgroup, defaultMain, env, nf, whnf, whnfIO)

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

-- | Links a moving entity to a time offset, as the notes of the game are.
newtype Offset = Offset Int

instance (MonadIO m) => Component m Offset

-- | A world of rectangles that are children of one window entity.
newtype Scene = Scene (World IO)

instance NFData Scene where
  rnf = rwhnf

scene :: Int -> IO Scene
scene n = do
  world <- newWorld
  _ <- flip runAccess world $ do
    root <- spawn mempty
    replicateM n $
      spawn $
        bundle (Rectangle 80 16)
          <> bundle (transform2d {transformTranslation = V2 10 20} :: Transform2D)
          <> bundle (color 1 1 1 1)
          <> bundle (Parent root)
          <> bundle (Offset 1)
  pure (Scene world)

-- | What the draw step of a frame does without OpenGL: query the rectangles,
-- find their global transforms and build their vertices.
drawStep :: Scene -> IO Int
drawStep (Scene world) = flip runAccess world $ do
  found <- system (runQuery ((,,) <$> entity <*> query <*> query)) :: Access IO (V.Vector (EntityID, Rectangle, Material))
  foldM
    ( \total (e, shape, _) -> do
        _ <- globalTransform2D e
        pure $! total + length (rectangleVertices shape)
    )
    0
    found

-- | What the update step of a frame does: move every entity that has an offset.
updateStep :: Scene -> IO Int
updateStep (Scene world) = flip runAccess world $ do
  found <-
    system . runQuery $
      queryMapWith_ (\(Offset o) tr -> (tr :: Transform2D) {transformTranslation = V2 o o}) (query :: Query IO Offset) ::
      Access IO (V.Vector ())
  pure $! V.length found

main :: IO ()
main =
  defaultMain
    [ bgroup
        "frame"
        [ bgroup (show n) [env (scene n) $ \fixture -> bgroup "ecs" [bench "draw step" (whnfIO (drawStep fixture)), bench "update step" (whnfIO (updateStep fixture))]] | n <- [10, 100, 1000, 10000]
        ],
      bgroup "layoutText" [bench (show n ++ " characters") (whnf (placedSum . layoutText glyphOf) (textOf n)) | n <- [10, 100, 1000]],
      bgroup "textAdvance" [bench (show n ++ " characters") (whnf (textAdvance glyphOf) (textOf n)) | n <- [10, 100, 1000]],
      bench "packShelves, 95 glyphs into 512 pixels" $
        whnf (maybe 0 (\(h, positions) -> h + Map.size positions) . packShelves 512) glyphSizes,
      bench "composeAtlas, 95 glyphs into 512 by 512" $
        nf (composeAtlas 512 512) atlasGlyphs
    ]
