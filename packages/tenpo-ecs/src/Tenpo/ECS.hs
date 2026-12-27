{-# OPTIONS_GHC -Wno-missing-import-lists #-}

-- | A small Entity-Component-System for games. This module only re-exports.
module Tenpo.ECS (module Tenpo.ECS.Core, module Tenpo.ECS.Hierarchy) where

import Tenpo.ECS.Core
import Tenpo.ECS.Hierarchy
