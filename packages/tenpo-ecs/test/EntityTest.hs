module EntityTest (test_spawnAndLookup, test_despawn, test_entities, test_worlds) where

import Data.Functor.Identity (runIdentity)
import Data.Vector qualified as V
import Support (Position (Position), Velocity (Velocity))
import Tenpo.ECS
  ( Access,
    EntityID (EntityID),
    Query,
    bundle,
    despawn,
    insert,
    query,
    remove,
    runAccess,
    runAccess_,
    runQuery,
    spawn,
    spawn_,
    system,
  )
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.World.Internal (emptyWorld)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

test_spawnAndLookup :: TestTree
test_spawnAndLookup =
  testGroup
    "spawn and lookup"
    [ testCase "returns what was spawned" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
          (,) <$> ECS.lookup e <*> ECS.lookup e
        result @?= (Just (Position 1), Just (Velocity 2) :: Maybe Velocity),
      testCase "returns Nothing for a missing component" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1))
          ECS.lookup e
        result @?= (Nothing :: Maybe Velocity),
      testCase "removes a component" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1))
          removed <- remove e
          after <- ECS.lookup e
          pure (removed, after :: Maybe Position)
        result @?= (Just (Position 1), Nothing)
    ]

test_despawn :: TestTree
test_despawn =
  testGroup
    "despawn"
    [ testCase "removes every component of the entity" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
          despawn e
          (,) <$> ECS.lookup e <*> ECS.lookup e
        result @?= (Nothing :: Maybe Position, Nothing :: Maybe Velocity)
    ]

test_entities :: TestTree
test_entities =
  testGroup
    "entities"
    [ testCase "gives every spawned entity a distinct, increasing id" $ do
        ids <- runAccess_ (sequence [spawn mempty, spawn mempty, spawn mempty])
        and (zipWith (<) ids (drop 1 ids)) @?= True,
      testCase "does not reuse the id of a despawned entity" $ do
        (a, b) <- runAccess_ $ do
          a <- spawn mempty
          despawn a
          b <- spawn mempty
          pure (a, b)
        assertBool "the id of a despawned entity is not reused" (b /= a),
      testCase "inserts components into an existing entity" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1))
          insert e (bundle (Velocity 2))
          (,) <$> ECS.lookup e <*> ECS.lookup e
        result @?= (Just (Position 1), Just (Velocity 2) :: Maybe Velocity),
      testCase "replaces a component of the same type and keeps the others" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
          insert e (bundle (Position 9))
          (,) <$> ECS.lookup e <*> ECS.lookup e
        result @?= (Just (Position 9), Just (Velocity 2) :: Maybe Velocity),
      testCase "spawn_ spawns an entity that queries find" $ do
        result <- runAccess_ $ do
          spawn_ (bundle (Position 1))
          system (runQuery (query :: Query IO Position))
        V.toList result @?= [Position 1],
      testCase "returns Nothing when removing a component the entity lacks" $ do
        result <- runAccess_ $ do
          e <- spawn (bundle (Position 1))
          remove e
        result @?= (Nothing :: Maybe Velocity),
      testCase "leaves other entities alone when removing a component" $ do
        result <- runAccess_ $ do
          a <- spawn (bundle (Position 1))
          b <- spawn (bundle (Position 2))
          _ <- remove a :: Access IO (Maybe Position)
          ECS.lookup b
        result @?= Just (Position 2),
      testCase "ignores despawning an entity that does not exist" $
        runAccess_ (despawn (EntityID 999)) >>= (@?= ()),
      testCase "ignores despawning an entity twice" $
        runAccess_ (spawn (bundle (Position 1)) >>= \e -> despawn e >> despawn e) >>= (@?= ())
    ]

test_worlds :: TestTree
test_worlds =
  testGroup
    "worlds"
    [ testCase "keeps entities and components across runAccess calls" $ do
        (e, world) <- runAccess (spawn (bundle (Position 5))) emptyWorld
        (result, _) <- runAccess (ECS.lookup e) world
        result @?= Just (Position 5),
      testCase "works in a pure monad" $
        runIdentity
          ( runAccess_ $ do
              e <- spawn (bundle (Position 1))
              ECS.lookup e
          )
          @?= Just (Position 1)
    ]
