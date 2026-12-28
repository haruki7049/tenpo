module FontTest (test_theEmbeddedFontMPLUS2Regular) where

import Assets (fontBytes)
import Control.Exception (SomeException, try)
import Data.ByteString qualified as B
import Tenpo.ECS.GL.Font (GlyphInfo (glyphAdvance, glyphHeight, glyphWidth), Raster (Raster), printableAscii, rasterizeFont)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

test_theEmbeddedFontMPLUS2Regular :: TestTree
test_theEmbeddedFontMPLUS2Regular =
  testGroup
    "the embedded font (M PLUS 2 Regular)"
    [ testCase "has a glyph for every printable ASCII character" $ do
        (_, drawn) <- rasterizeFont fontBytes 32 printableAscii
        map fst drawn @?= printableAscii,
      testCase "gives every glyph one byte per pixel" $ do
        (missing, drawn) <- rasterizeFont fontBytes 32 printableAscii
        all (\(Raster g pixels) -> B.length pixels == glyphWidth g * glyphHeight g) (missing : map snd drawn) @?= True,
      testCase "draws a letter with ink, and a space without pixels but with an advance" $ do
        (_, drawn) <- rasterizeFont fontBytes 32 printableAscii
        Just (Raster a aPixels) <- pure (lookup 'A' drawn)
        Just (Raster s sPixels) <- pure (lookup ' ' drawn)
        (glyphWidth a > 0, glyphHeight a > 0, glyphAdvance a > 0, B.any (> 0) aPixels) @?= (True, True, True, True)
        (glyphWidth s, glyphHeight s, B.length sPixels, glyphAdvance s > 0) @?= (0, 0, 0, True),
      testCase "draws a capital taller than a small x" $ do
        (_, drawn) <- rasterizeFont fontBytes 32 "Ax"
        let heightOf c = [glyphHeight g | (c', Raster g _) <- drawn, c' == c]
        (heightOf 'x' < heightOf 'A') @?= True,
      testCase "draws bigger glyphs at a bigger pixel height" $ do
        (_, small) <- rasterizeFont fontBytes 16 "A"
        (_, big) <- rasterizeFont fontBytes 64 "A"
        let heightOf drawn = [glyphHeight g | (_, Raster g _) <- drawn]
        and (zipWith (<) (heightOf small) (heightOf big)) @?= True,
      testCase "leaves out a repeated character and one the font does not have" $ do
        (_, drawn) <- rasterizeFont fontBytes 32 "AA\1114111"
        map fst drawn @?= "A",
      testCase "fails on bytes that are not a font" $
        do
          result <- try (rasterizeFont (B.pack [1, 2, 3]) 32 "A")
          case result of
            Left (_ :: SomeException) -> pure ()
            Right _ -> assertFailure "expected an exception"
    ]
