module Main (main) where

import Control.Monad.IO.Class (liftIO)
import Data.Functor.Identity (runIdentity)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Vector qualified as V
import Tenpo.ECS
  ( Access,
    Children (Children),
    Component (componentOnChange, componentOnInsert, componentOnRemove),
    EntityID (EntityID),
    Parent (Parent),
    Query,
    bundle,
    despawn,
    entity,
    insert,
    query,
    queryFilter,
    queryMap,
    queryMapM,
    queryMapWith_,
    queryMaybe,
    readQuery,
    remove,
    runAccess,
    runAccess_,
    runQuery,
    runQueryFiltered,
    runQuerySingle,
    runQuerySingleMaybe,
    spawn,
    spawn_,
    system,
    with,
    without,
  )
import Tenpo.ECS qualified as ECS
import Tenpo.ECS.World.Internal (emptyWorld)
import Test.Hspec (anyErrorCall, describe, hspec, it, shouldBe, shouldNotBe, shouldReturn, shouldThrow)

newtype Position = Position Int deriving (Eq, Show)

newtype Velocity = Velocity Int deriving (Eq, Show)

data Marker = Marker deriving (Eq, Show)

-- | Logs its hooks, and whether it is in the world while a hook runs.
data Logged = Logged (IORef [String]) Int

instance (Monad m) => Component m Position

instance (Monad m) => Component m Velocity

instance (Monad m) => Component m Marker

instance Component IO Logged where
  componentOnInsert e (Logged ref v) = do
    present <- isJust <$> (ECS.lookup e :: Access IO (Maybe Logged))
    liftIO (modifyIORef' ref (("insert " ++ show v ++ " present=" ++ show present) :))
  componentOnChange e (Logged ref old) (Logged _ new) = do
    present <- isJust <$> (ECS.lookup e :: Access IO (Maybe Logged))
    liftIO (modifyIORef' ref (("change " ++ show old ++ " " ++ show new ++ " present=" ++ show present) :))
  componentOnRemove e (Logged ref v) = do
    present <- isJust <$> (ECS.lookup e :: Access IO (Maybe Logged))
    liftIO (modifyIORef' ref (("remove " ++ show v ++ " present=" ++ show present) :))

main :: IO ()
main = hspec $ do
  describe "spawn and lookup" $ do
    it "returns what was spawned" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
        (,) <$> ECS.lookup e <*> ECS.lookup e
      result `shouldBe` (Just (Position 1), Just (Velocity 2) :: Maybe Velocity)

    it "returns Nothing for a missing component" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        ECS.lookup e
      result `shouldBe` (Nothing :: Maybe Velocity)

    it "removes a component" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        removed <- remove e
        after <- ECS.lookup e
        pure (removed, after :: Maybe Position)
      result `shouldBe` (Just (Position 1), Nothing)

  describe "queries" $ do
    it "matches entities that have every queried component" $ do
      result <- runAccess_ $ do
        _ <- spawn (bundle (Position 1))
        _ <- spawn (bundle (Position 2) <> bundle (Velocity 5))
        system (runQuery ((,) <$> query <*> (query :: Query IO Velocity)))
      result `shouldBe` pure (Position 2, Velocity 5)

    it "writes the result of queryMap back" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        _ <- system (runQuery (queryMap (\(Position p) -> Position (p + 10))))
        ECS.lookup e
      result `shouldBe` Just (Position 11)

    it "updates a component from another one with queryMapWith_" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 3))
        _ <- system (runQuery (queryMapWith_ (\(Velocity v) (Position p) -> Position (p + v)) query))
        ECS.lookup e
      result `shouldBe` Just (Position 4)

    it "respects with and without filters" $ do
      result <- runAccess_ $ do
        a <- spawn (bundle (Position 1) <> bundle Marker)
        _ <- spawn (bundle (Position 2))
        withMarker <- system (runQueryFiltered entity (with @Marker))
        withoutMarker <- system (runQueryFiltered ((,) <$> entity <*> (query :: Query IO Position)) (without @Marker))
        pure (a, withMarker, fmap snd withoutMarker)
      let (a, withMarker, withoutMarker) = result
      withMarker `shouldBe` pure a
      withoutMarker `shouldBe` pure (Position 2)

  describe "hierarchy" $ do
    it "keeps Children up to date through Parent" $ do
      result <- runAccess_ $ do
        parent <- spawn mempty
        c1 <- spawn (bundle (Parent parent))
        c2 <- spawn (bundle (Parent parent))
        children <- ECS.lookup parent
        pure (children, Set.fromList [c1, c2])
      fst result `shouldBe` Just (Children (snd result))

    it "removes a despawned child from its parent" $ do
      result <- runAccess_ $ do
        parent <- spawn mempty
        child <- spawn (bundle (Parent parent))
        despawn child
        ECS.lookup parent
      result `shouldBe` Just (Children Set.empty)

  describe "despawn" $ do
    it "removes every component of the entity" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
        despawn e
        (,) <$> ECS.lookup e <*> ECS.lookup e
      result `shouldBe` (Nothing :: Maybe Position, Nothing :: Maybe Velocity)

  describe "entities" $ do
    it "gives every spawned entity a distinct, increasing id" $ do
      ids <- runAccess_ (sequence [spawn mempty, spawn mempty, spawn mempty])
      and (zipWith (<) ids (drop 1 ids)) `shouldBe` True

    it "does not reuse the id of a despawned entity" $ do
      (a, b) <- runAccess_ $ do
        a <- spawn mempty
        despawn a
        b <- spawn mempty
        pure (a, b)
      b `shouldNotBe` a

    it "inserts components into an existing entity" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        insert e (bundle (Velocity 2))
        (,) <$> ECS.lookup e <*> ECS.lookup e
      result `shouldBe` (Just (Position 1), Just (Velocity 2) :: Maybe Velocity)

    it "replaces a component of the same type and keeps the others" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1) <> bundle (Velocity 2))
        insert e (bundle (Position 9))
        (,) <$> ECS.lookup e <*> ECS.lookup e
      result `shouldBe` (Just (Position 9), Just (Velocity 2) :: Maybe Velocity)

    it "spawn_ spawns an entity that queries find" $ do
      result <- runAccess_ $ do
        spawn_ (bundle (Position 1))
        system (runQuery (query :: Query IO Position))
      V.toList result `shouldBe` [Position 1]

    it "returns Nothing when removing a component the entity lacks" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        remove e
      result `shouldBe` (Nothing :: Maybe Velocity)

    it "leaves other entities alone when removing a component" $ do
      result <- runAccess_ $ do
        a <- spawn (bundle (Position 1))
        b <- spawn (bundle (Position 2))
        _ <- remove a :: Access IO (Maybe Position)
        ECS.lookup b
      result `shouldBe` Just (Position 2)

    it "ignores despawning an entity that does not exist" $
      runAccess_ (despawn (EntityID 999)) `shouldReturn` ()

    it "ignores despawning an entity twice" $
      runAccess_ (spawn (bundle (Position 1)) >>= \e -> despawn e >> despawn e) `shouldReturn` ()

  describe "hooks" $ do
    it "runs insert, change and remove hooks after the world is updated" $ do
      ref <- newIORef []
      runAccess_ $ do
        e <- spawn (bundle (Logged ref 1))
        insert e (bundle (Logged ref 2))
        _ <- remove e :: Access IO (Maybe Logged)
        pure ()
      reverse <$> readIORef ref
        `shouldReturn` ["insert 1 present=True", "change 1 2 present=True", "remove 2 present=False"]

    it "runs the remove hook of a component when its entity is despawned" $ do
      ref <- newIORef []
      runAccess_ $ do
        e <- spawn (bundle (Logged ref 7) <> bundle (Position 1))
        despawn e
      reverse <$> readIORef ref `shouldReturn` ["insert 7 present=True", "remove 7 present=False"]

    it "does not run the remove hook when the component is absent" $ do
      ref <- newIORef ([] :: [String])
      runAccess_ $ do
        e <- spawn (bundle (Position 1))
        _ <- remove e :: Access IO (Maybe Logged)
        despawn e
      readIORef ref `shouldReturn` []

  describe "queries, more" $ do
    it "matches entities without components when the query needs none" $ do
      result <- runAccess_ $ do
        _ <- spawn mempty
        _ <- spawn (bundle (Position 1))
        system (runQuery entity)
      length result `shouldBe` 2

    it "returns entities in ascending id order" $ do
      (ids, found) <- runAccess_ $ do
        ids <- sequence [spawn (bundle (Position n)) | n <- [1 .. 5]]
        found <- system (runQuery entity)
        pure (ids, V.toList found)
      found `shouldBe` ids

    it "does not match despawned entities" $ do
      result <- runAccess_ $ do
        a <- spawn (bundle (Position 1))
        _ <- spawn (bundle (Position 2))
        despawn a
        system (runQuery (query :: Query IO Position))
      V.toList result `shouldBe` [Position 2]

    it "queryMaybe yields Nothing for entities without the component" $ do
      result <- runAccess_ $ do
        _ <- spawn (bundle (Position 1) <> bundle (Velocity 3))
        _ <- spawn (bundle (Position 2))
        system (runQuery ((,) <$> (query :: Query IO Position) <*> (queryMaybe :: Query IO (Maybe Velocity))))
      V.toList result `shouldBe` [(Position 1, Just (Velocity 3)), (Position 2, Nothing)]

    it "queryFilter keeps only the values that satisfy the predicate" $ do
      result <- runAccess_ $ do
        mapM_ (spawn . bundle . Position) [1 .. 6]
        system (runQuery (queryFilter (\(Position p) -> even p) query))
      V.toList result `shouldBe` [Position 2, Position 4, Position 6]

    it "queryMapM runs its action once per matching entity" $ do
      counter <- newIORef (0 :: Int)
      result <- runAccess_ $ do
        mapM_ (spawn . bundle . Position) [1, 2, 3]
        _ <- spawn (bundle (Velocity 0))
        system (runQuery (queryMapM (\(Position p) -> modifyIORef' counter (+ 1) >> pure (Position (p * 2)))))
      readIORef counter `shouldReturn` 3
      V.toList result `shouldBe` [Position 2, Position 4, Position 6]

    it "readQuery does not write back, runQuery does" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Position 1))
        _ <- system (readQuery (queryMap (\(Position p) -> Position (p + 1))))
        afterRead <- ECS.lookup e
        _ <- system (runQuery (queryMap (\(Position p) -> Position (p + 1))))
        afterRun <- ECS.lookup e
        pure (afterRead, afterRun)
      result `shouldBe` (Just (Position 1), Just (Position 2))

    it "queryMapWith_ leaves entities without the written component alone" $ do
      result <- runAccess_ $ do
        e <- spawn (bundle (Velocity 3))
        _ <- system (runQuery (queryMapWith_ (\(Velocity v) (Position p) -> Position (p + v)) query))
        ECS.lookup e
      result `shouldBe` (Nothing :: Maybe Position)

    it "combines with and without" $ do
      result <- runAccess_ $ do
        _ <- spawn (bundle (Position 1) <> bundle Marker <> bundle (Velocity 1))
        b <- spawn (bundle (Position 2) <> bundle Marker)
        _ <- spawn (bundle (Position 3))
        found <- system (runQueryFiltered entity (with @Marker <> without @Velocity))
        pure (b, V.toList found)
      result `shouldBe` (fst result, [fst result])

    it "without a type nobody has matches every entity" $ do
      result <- runAccess_ $ do
        _ <- spawn (bundle (Position 1))
        _ <- spawn (bundle (Position 2))
        system (runQueryFiltered entity (without @Velocity))
      length result `shouldBe` 2

    it "runQuerySingle returns the only match" $ do
      result <- runAccess_ $ do
        _ <- spawn (bundle (Position 4))
        system (runQuerySingle (query :: Query IO Position))
      result `shouldBe` Position 4

    it "runQuerySingle fails with no match or with two" $ do
      runAccess_ (system (runQuerySingle (query :: Query IO Position))) `shouldThrow` anyErrorCall
      runAccess_ (spawn_ (bundle (Position 1)) >> spawn_ (bundle (Position 2)) >> system (runQuerySingle (query :: Query IO Position)))
        `shouldThrow` anyErrorCall

    it "runQuerySingleMaybe gives Nothing for no match or two" $ do
      none <- runAccess_ (system (runQuerySingleMaybe (query :: Query IO Position)))
      none `shouldBe` Nothing
      two <- runAccess_ (spawn_ (bundle (Position 1)) >> spawn_ (bundle (Position 2)) >> system (runQuerySingleMaybe (query :: Query IO Position)))
      two `shouldBe` Nothing
      one <- runAccess_ (spawn_ (bundle (Position 1)) >> system (runQuerySingleMaybe (query :: Query IO Position)))
      one `shouldBe` Just (Position 1)

  describe "hierarchy, more" $ do
    it "moves a child to the new parent when its Parent changes" $ do
      result <- runAccess_ $ do
        p1 <- spawn mempty
        p2 <- spawn mempty
        child <- spawn (bundle (Parent p1))
        insert child (bundle (Parent p2))
        (,,) child <$> ECS.lookup p1 <*> ECS.lookup p2
      let (child, c1, c2) = result
      (c1, c2) `shouldBe` (Just (Children Set.empty), Just (Children (Set.singleton child)))

    it "removes a child from its parent when the Parent component is removed" $ do
      result <- runAccess_ $ do
        parent <- spawn mempty
        child <- spawn (bundle (Parent parent))
        _ <- remove child :: Access IO (Maybe Parent)
        ECS.lookup parent
      result `shouldBe` Just (Children Set.empty)

    it "keeps the other children when one is despawned" $ do
      result <- runAccess_ $ do
        parent <- spawn mempty
        a <- spawn (bundle (Parent parent))
        b <- spawn (bundle (Parent parent))
        despawn a
        (,) b <$> ECS.lookup parent
      result `shouldBe` (fst result, Just (Children (Set.singleton (fst result))))

    it "allows despawning a child after its parent" $
      runAccess_
        ( do
            parent <- spawn mempty
            child <- spawn (bundle (Parent parent))
            despawn parent
            despawn child
        )
        `shouldReturn` ()

  describe "worlds" $ do
    it "keeps entities and components across runAccess calls" $ do
      (e, world) <- runAccess (spawn (bundle (Position 5))) emptyWorld
      (result, _) <- runAccess (ECS.lookup e) world
      result `shouldBe` Just (Position 5)

    it "works in a pure monad" $
      runIdentity
        ( runAccess_ $ do
            e <- spawn (bundle (Position 1))
            ECS.lookup e
        )
        `shouldBe` Just (Position 1)
