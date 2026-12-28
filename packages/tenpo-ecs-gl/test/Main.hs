module Main (main) where

import Data.Bits ((.&.))
import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Tenpo.ECS.GL.D2.Shape (Circle (Circle), Rectangle (Rectangle), Triangle (Triangle), circleVertices, rectangleVertices, triangleVertices)
import Tenpo.ECS.GL.Font (GlyphInfo (GlyphInfo), composeAtlas)
import Tenpo.ECS.GL.Font.Atlas (nextPowerOfTwo, packShelves)
import Tenpo.ECS.GL.Material (Material (SolidColor), color)
import Tenpo.ECS.GL.Text (PlacedGlyph (PlacedGlyph), layoutText, textAdvance)
import Test.Hspec (describe, hspec, it, shouldBe, shouldSatisfy)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (choose, forAll, listOf)

main :: IO ()
main = hspec $ do
  describe "Atlas.nextPowerOfTwo" $
    it "rounds up" $
      map nextPowerOfTwo [0, 1, 2, 3, 100, 512, 513] `shouldBe` [1, 1, 2, 4, 128, 512, 1024]

  describe "Atlas.packShelves" $ do
    it "fills a row before starting the next" $ do
      Just (height, positions) <- pure (packShelves 10 [('a', (4, 4)), ('b', (4, 4)), ('c', (4, 4))])
      height `shouldBe` 10
      Map.elems positions `shouldSatisfy` (\ps -> length ps == 3)
      Map.lookup 'a' positions `shouldBe` Just (0, 0)
      Map.lookup 'b' positions `shouldBe` Just (5, 0)
      Map.lookup 'c' positions `shouldBe` Just (0, 5)
    it "never overlaps two bitmaps" $ do
      let sizes = [(c, (w, h)) | (c, w, h) <- zip3 ['a' ..] [3, 7, 5, 2, 9, 4, 6, 8, 3, 5] [4, 9, 2, 6, 3, 8, 5, 7, 6, 2]]
      Just (height, positions) <- pure (packShelves 20 sizes)
      let rects = [(x, y, w, h) | (c, (w, h)) <- sizes, Just (x, y) <- [Map.lookup c positions]]
          overlap (x1, y1, w1, h1) (x2, y2, w2, h2) = x1 < x2 + w2 && x2 < x1 + w1 && y1 < y2 + h2 && y2 < y1 + h1
      [(a, b) | (i, a) <- zip [0 :: Int ..] rects, (j, b) <- zip [0 ..] rects, i < j, overlap a b] `shouldBe` []
      all (\(x, y, w, h) -> x + w <= 20 && y + h <= height) rects `shouldBe` True
    it "places bitmaps without pixels at the origin and gives them no room" $ do
      Just (height, positions) <- pure (packShelves 10 [(' ', (0, 0)), ('a', (4, 4))])
      height `shouldBe` 5
      Map.lookup ' ' positions `shouldBe` Just (0, 0)
    it "fails when a bitmap is wider than the atlas" $
      packShelves 4 [('a', (4, 4))] `shouldBe` Nothing

  describe "properties" $ do
    prop "nextPowerOfTwo gives the smallest power of two that is large enough" $
      forAll (choose (1, 100000)) $ \n ->
        let p = nextPowerOfTwo n in p >= n && p < 2 * n && p .&. (p - 1) == 0
    prop "packShelves places every bitmap inside the atlas without overlap" $
      forAll (choose (8, 64)) $ \width ->
        forAll (listOf ((,) <$> choose (0, width - 2) <*> choose (0, 30))) $ \sizes ->
          let items = zip ['a' ..] sizes
           in case packShelves width items of
                Nothing -> False
                Just (height, positions) ->
                  let placed = [(x, y, w, h) | (c, (w, h)) <- items, w > 0, h > 0, Just (x, y) <- [Map.lookup c positions]]
                      overlap (x1, y1, w1, h1) (x2, y2, w2, h2) = x1 < x2 + w2 && x2 < x1 + w1 && y1 < y2 + h2 && y2 < y1 + h1
                   in length placed == length [() | (_, (w, h)) <- items, w > 0, h > 0]
                        && all (\(x, y, w, h) -> x + w <= width && y + h <= height) placed
                        && and [not (overlap a b) | (i, a) <- zip [0 :: Int ..] placed, (j, b) <- zip [0 ..] placed, i < j]
                        && and [Map.lookup c positions == Just (0, 0) | (c, (w, h)) <- items, w <= 0 || h <= 0]

  describe "Font.composeAtlas" $ do
    it "has one byte per pixel and starts empty" $ do
      B.length (composeAtlas 4 3 []) `shouldBe` 12
      B.unpack (composeAtlas 4 3 []) `shouldBe` replicate 12 0
    it "copies a bitmap row by row to its place" $
      B.unpack (composeAtlas 4 3 [(GlyphInfo 0 0 0 2 2 1 1, B.pack [1, 2, 3, 4])])
        `shouldBe` [0, 0, 0, 0, 0, 1, 2, 0, 0, 3, 4, 0]
    it "places two bitmaps side by side without mixing them" $
      B.unpack (composeAtlas 4 2 [(GlyphInfo 0 0 0 2 2 0 0, B.pack [1, 2, 3, 4]), (GlyphInfo 0 0 0 2 2 2 0, B.pack [5, 6, 7, 8])])
        `shouldBe` [1, 2, 5, 6, 3, 4, 7, 8]
    it "fills the first and the last pixel of the atlas" $
      B.unpack (composeAtlas 3 2 [(GlyphInfo 0 0 0 3 2 0 0, B.pack [1 .. 6])]) `shouldBe` [1 .. 6]
    it "ignores a glyph without pixels" $
      B.unpack (composeAtlas 2 2 [(GlyphInfo 8 0 0 0 0 0 0, B.empty)]) `shouldBe` [0, 0, 0, 0]

  describe "Text.layoutText" $ do
    it "moves the pen by the advance and applies the bearings" $
      layoutText glyphOf "ab"
        `shouldBe` [PlacedGlyph 1 (-1) (glyphOf 'a'), PlacedGlyph 9 (-1) (glyphOf 'b')]
    it "leaves out glyphs without pixels, but moves the pen" $
      layoutText glyphOf "a b"
        `shouldBe` [PlacedGlyph 1 (-1) (glyphOf 'a'), PlacedGlyph 17 (-1) (glyphOf 'b')]
    it "ignores control characters" $
      layoutText glyphOf "a\nb" `shouldBe` layoutText glyphOf "ab"
    it "has no glyphs for an empty string" $
      layoutText glyphOf "" `shouldBe` []

  describe "Text.textAdvance" $
    it "adds the advances" $
      textAdvance glyphOf "a b" `shouldBe` 24
  describe "Text.textAdvance, more" $
    it "ignores control characters" $
      textAdvance glyphOf "a\nb" `shouldBe` 16

  describe "Shape" $ do
    it "lists the corners of a rectangle counter-clockwise from the lower left" $
      rectangleVertices (Rectangle 4 2) `shouldBe` [(-2, -1), (2, -1), (2, 1), (-2, 1)]
    it "centers a rectangle on the origin" $ do
      let vs = rectangleVertices (Rectangle 10 6)
      (sum (map fst vs), sum (map snd vs)) `shouldBe` (0, 0)
    it "keeps the corners of a triangle in order" $
      triangleVertices (Triangle 0 0 1 0 0 1) `shouldBe` [(0, 0), (1, 0), (0, 1)]
    it "makes a fan of the center and the closed rim for a circle" $ do
      let vs = circleVertices (Circle 5 8)
      length vs `shouldBe` 10
      take 1 vs `shouldBe` [(0, 0)]
      all (\(x, y) -> abs (sqrt (x * x + y * y) - 5) < 1e-4) (drop 1 vs) `shouldBe` True
      let (x0, y0) = vs !! 1
          (xn, yn) = last vs
      (abs (x0 - xn) < 1e-4 && abs (y0 - yn) < 1e-4) `shouldBe` True
    it "uses at least three segments for a circle" $ do
      length (circleVertices (Circle 1 0)) `shouldBe` 5
      length (circleVertices (Circle 1 (-4))) `shouldBe` 5

  describe "Material.color" $
    it "makes a solid color" $
      color 1 0.5 0 1 `shouldBe` SolidColor 1 0.5 0 1
  where
    -- 'a' and 'b': 6 wide, 8 high, bearing (1, 7), advance 8. ' ' has no pixels.
    glyphOf ' ' = GlyphInfo 8 0 0 0 0 0 0
    glyphOf _ = GlyphInfo 8 1 7 6 8 0 0
