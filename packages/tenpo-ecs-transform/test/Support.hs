-- | Helpers shared by the test modules.
module Support (at) where

import Tenpo.ECS.Transform (Transform (transformTranslation), Transform2D, V2 (V2), transform2d)

-- | The identity transform moved to a place.
at :: Int -> Int -> Transform2D
at x y = transform2d {transformTranslation = V2 x y}
