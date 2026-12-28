-- The monoid laws are what these tests check, so hlint must not simplify them.
{- HLINT ignore "Monoid law, left identity" -}
{- HLINT ignore "Monoid law, right identity" -}

module KeysTest (test_keysQueries, test_keyStatesMonoid, test_properties) where

import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Tenpo.ECS.GLFW
  ( Key (Key'A, Key'D),
    KeyStates (KeyStates, keysJustPressed, keysJustUnpressed, keysPressTimes),
    Keys (Keys, keyStates, keysPressed),
    keyJustPressed,
    keyJustUnpressed,
    keyPressTime,
    keyPressed,
  )
import Test.QuickCheck (Gen, choose, elements, forAll, listOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

test_keysQueries :: TestTree
test_keysQueries =
  testGroup
    "Keys queries"
    [ testCase "keyPressed looks at the held keys" $ do
        keyPressed Key'A sampleKeys @?= True
        keyPressed Key'D sampleKeys @?= False,
      testCase "keyJustPressed looks at the presses of the frame" $ do
        keyJustPressed Key'D sampleKeys @?= True
        keyJustPressed Key'A sampleKeys @?= False,
      testCase "keyJustUnpressed looks at the releases of the frame" $ do
        keyJustUnpressed Key'A sampleKeys @?= True
        keyJustUnpressed Key'D sampleKeys @?= False,
      testCase "keyPressTime gives the stamp of a press" $ do
        keyPressTime Key'D sampleKeys @?= Just 1.5
        keyPressTime Key'A sampleKeys @?= Nothing
    ]

test_keyStatesMonoid :: TestTree
test_keyStatesMonoid =
  testGroup
    "KeyStates monoid"
    [ testCase "has no keys in mempty" $
        (mempty :: KeyStates) @?= KeyStates Set.empty Set.empty Map.empty,
      testCase "unites the sets and keeps the earliest press time" $ do
        let a = KeyStates (Set.fromList [Key'A]) Set.empty (Map.fromList [(Key'A, 5)])
            b = KeyStates (Set.fromList [Key'A, Key'D]) (Set.fromList [Key'D]) (Map.fromList [(Key'A, 2), (Key'D, 9)])
        a <> b
          @?= KeyStates
            (Set.fromList [Key'A, Key'D])
            (Set.fromList [Key'D])
            (Map.fromList [(Key'A, 2), (Key'D, 9)])
    ]

test_properties :: TestTree
test_properties =
  testGroup
    "properties"
    [ testProperty "KeyStates is a monoid" $
        forAll ((,,) <$> genStates <*> genStates <*> genStates) $ \(a, b, c) ->
          (a <> b) <> c == a <> (b <> c) && mempty <> a == a && a <> mempty == a,
      testProperty "Keys is a monoid" $
        forAll ((,,) <$> genKeys <*> genKeys <*> genKeys) $ \(a, b, c) ->
          (a <> b) <> c == a <> (b <> c) && mempty <> a == a && a <> mempty == a,
      testProperty "the press time of a combined KeyStates is the earlier one" $
        forAll ((,) <$> genStates <*> genStates) $ \(a, b) ->
          and
            [ Map.lookup k (keysPressTimes (a <> b)) == Just (minimum (catMaybes [Map.lookup k (keysPressTimes a), Map.lookup k (keysPressTimes b)]))
            | k <- Map.keys (keysPressTimes a <> keysPressTimes b)
            ]
    ]

genKey :: Gen Key
genKey = elements [minBound .. maxBound]

genStates :: Gen KeyStates
genStates =
  KeyStates
    . Set.fromList
    <$> listOf genKey
    <*> (Set.fromList <$> listOf genKey)
    <*> (Map.fromList <$> listOf ((,) <$> genKey <*> (fromIntegral <$> choose (0, 100 :: Int))))

genKeys :: Gen Keys
genKeys = Keys . Set.fromList <$> listOf genKey <*> genStates

-- | D was just pressed (at 1.5), A was just released, and A is held.
sampleKeys :: Keys
sampleKeys =
  Keys
    { keysPressed = Set.fromList [Key'A],
      keyStates =
        KeyStates
          { keysJustPressed = Set.fromList [Key'D],
            keysJustUnpressed = Set.fromList [Key'A],
            keysPressTimes = Map.fromList [(Key'D, 1.5)]
          }
    }
