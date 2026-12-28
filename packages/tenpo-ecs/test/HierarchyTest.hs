module HierarchyTest (test_hierarchy, test_hierarchyMore) where

import Data.IntSet qualified as IntSet
import Tenpo.ECS (Access, Children (Children), EntityID (EntityID), Parent (Parent), bundle, despawn, insert, remove, runAccess_, spawn)
import Tenpo.ECS qualified as ECS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

idsOf :: [EntityID] -> IntSet.IntSet
idsOf es = IntSet.fromList [i | EntityID i <- es]

test_hierarchy :: TestTree
test_hierarchy =
  testGroup
    "hierarchy"
    [ testCase "keeps Children up to date through Parent" $ do
        result <- runAccess_ $ do
          parent <- spawn mempty
          c1 <- spawn (bundle (Parent parent))
          c2 <- spawn (bundle (Parent parent))
          children <- ECS.lookup parent
          pure (children, idsOf [c1, c2])
        fst result @?= Just (Children (snd result)),
      testCase "removes a despawned child from its parent" $ do
        result <- runAccess_ $ do
          parent <- spawn mempty
          child <- spawn (bundle (Parent parent))
          despawn child
          ECS.lookup parent
        result @?= Just (Children IntSet.empty)
    ]

test_hierarchyMore :: TestTree
test_hierarchyMore =
  testGroup
    "hierarchy, more"
    [ testCase "moves a child to the new parent when its Parent changes" $ do
        result <- runAccess_ $ do
          p1 <- spawn mempty
          p2 <- spawn mempty
          child <- spawn (bundle (Parent p1))
          insert child (bundle (Parent p2))
          (,,) child <$> ECS.lookup p1 <*> ECS.lookup p2
        let (child, c1, c2) = result
        (c1, c2) @?= (Just (Children IntSet.empty), Just (Children (idsOf [child]))),
      testCase "removes a child from its parent when the Parent component is removed" $ do
        result <- runAccess_ $ do
          parent <- spawn mempty
          child <- spawn (bundle (Parent parent))
          _ <- remove child :: Access IO (Maybe Parent)
          ECS.lookup parent
        result @?= Just (Children IntSet.empty),
      testCase "keeps the other children when one is despawned" $ do
        result <- runAccess_ $ do
          parent <- spawn mempty
          a <- spawn (bundle (Parent parent))
          b <- spawn (bundle (Parent parent))
          despawn a
          (,) b <$> ECS.lookup parent
        result @?= (fst result, Just (Children (idsOf [fst result]))),
      testCase "allows despawning a child after its parent" $
        runAccess_
          ( do
              parent <- spawn mempty
              child <- spawn (bundle (Parent parent))
              despawn parent
              despawn child
          )
          >>= (@?= ())
    ]
