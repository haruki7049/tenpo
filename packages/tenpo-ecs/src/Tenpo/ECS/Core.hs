{-# OPTIONS_GHC -Wno-missing-import-lists #-}

-- | The core ECS API. This module only re-exports.
module Tenpo.ECS.Core
  ( module Tenpo.ECS.Access,
    module Tenpo.ECS.Bundle,
    module Tenpo.ECS.Component,
    module Tenpo.ECS.Entity,
    module Tenpo.ECS.Query,
    module Tenpo.ECS.System,
  )
where

import Tenpo.ECS.Access
import Tenpo.ECS.Bundle
import Tenpo.ECS.Component
import Tenpo.ECS.Entity
import Tenpo.ECS.Query
import Tenpo.ECS.System
