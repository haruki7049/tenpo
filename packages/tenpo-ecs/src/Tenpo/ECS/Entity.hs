-- | Entity identifiers.
module Tenpo.ECS.Entity (EntityID (EntityID, unEntityId)) where

-- | Unique entity identifier.
newtype EntityID = EntityID {unEntityId :: Int}
  deriving (Eq, Ord, Show)
