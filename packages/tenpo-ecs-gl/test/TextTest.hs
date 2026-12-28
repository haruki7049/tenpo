module TextTest (test_textLayoutText, test_textTextAdvance, test_textTextAdvanceMore) where

import Tenpo.ECS.GL.Font (GlyphInfo (GlyphInfo))
import Tenpo.ECS.GL.Text (PlacedGlyph (PlacedGlyph), layoutText, textAdvance)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_textLayoutText :: TestTree
test_textLayoutText =
  testGroup
    "Text.layoutText"
    [ testCase "moves the pen by the advance and applies the bearings" $
        layoutText glyphOf "ab"
          @?= [PlacedGlyph 1 (-1) (glyphOf 'a'), PlacedGlyph 9 (-1) (glyphOf 'b')],
      testCase "leaves out glyphs without pixels, but moves the pen" $
        layoutText glyphOf "a b"
          @?= [PlacedGlyph 1 (-1) (glyphOf 'a'), PlacedGlyph 17 (-1) (glyphOf 'b')],
      testCase "ignores control characters" $
        layoutText glyphOf "a\nb" @?= layoutText glyphOf "ab",
      testCase "has no glyphs for an empty string" $
        layoutText glyphOf "" @?= []
    ]

test_textTextAdvance :: TestTree
test_textTextAdvance =
  testGroup
    "Text.textAdvance"
    [ testCase "adds the advances" $
        textAdvance glyphOf "a b" @?= 24
    ]

test_textTextAdvanceMore :: TestTree
test_textTextAdvanceMore =
  testGroup
    "Text.textAdvance, more"
    [ testCase "ignores control characters" $
        textAdvance glyphOf "a\nb" @?= 16
    ]

-- | 'a' and 'b': 6 wide, 8 high, bearing (1, 7), advance 8. ' ' has no pixels.
glyphOf :: Char -> GlyphInfo
glyphOf ' ' = GlyphInfo 8 0 0 0 0 0 0
glyphOf _ = GlyphInfo 8 1 7 6 8 0 0
