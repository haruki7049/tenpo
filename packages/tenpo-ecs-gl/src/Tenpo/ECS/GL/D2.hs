-- | 2D rendering with fixed-function OpenGL.
--
-- The origin is the bottom left corner of the window and y points up. One
-- unit is one pixel of the window size.
module Tenpo.ECS.GL.D2
  ( render,
    Rectangle (..),
    Circle (..),
    Triangle (..),
    Material,
    color,
    Transform (..),
    Transform2D,
    transform2d,
    V2 (..),
  )
where

import Control.Monad (forM_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Vector qualified as V
import Graphics.Rendering.OpenGL qualified as GL
import Graphics.UI.GLFW qualified as GLFW
import Tenpo.ECS.Access (system)
import Tenpo.ECS.Entity (EntityID)
import Tenpo.ECS.GL.D2.Shape
  ( Circle (Circle, circleRadius, circleSegments),
    Rectangle (Rectangle, rectangleHeight, rectangleWidth),
    Triangle (Triangle, triangleX1, triangleX2, triangleX3, triangleY1, triangleY2, triangleY3),
    circleVertices,
    rectangleVertices,
    triangleVertices,
  )
import Tenpo.ECS.GL.Material (Material (SolidColor), color)
import Tenpo.ECS.GLFW (RawWindow (rawWindowHandle), Window (windowHeight, windowWidth))
import Tenpo.ECS.Query (entity, query)
import Tenpo.ECS.System (runQuery)
import Tenpo.ECS.Transform
  ( Transform (Transform, transformRotation, transformScale, transformTranslation),
    Transform2D,
    V2 (V2),
    globalTransform2D,
    transform2d,
  )
import Tenpo.ECS.World.Internal (Access)

-- | Draw every entity that has a shape and a 'Material'.
--
-- Does nothing without a window. Does not swap buffers: 'runAccessGLFW' does.
render :: (MonadIO m) => Access m ()
render = do
  windows <- system (runQuery ((,) <$> query <*> query))
  case V.toList windows of
    [] -> pure ()
    ((window, raw) : _) -> do
      liftIO (beginFrame window raw)
      rectangles <- system (runQuery ((,,) <$> entity <*> query <*> query))
      circles <- system (runQuery ((,,) <$> entity <*> query <*> query))
      triangles <- system (runQuery ((,,) <$> entity <*> query <*> query))
      forM_ rectangles $ \(e, shape, material) ->
        drawShape e material GL.Quads (rectangleVertices shape)
      forM_ circles $ \(e, shape, material) ->
        drawShape e material GL.TriangleFan (circleVertices shape)
      forM_ triangles $ \(e, shape, material) ->
        drawShape e material GL.Triangles (triangleVertices shape)

beginFrame :: Window -> RawWindow -> IO ()
beginFrame window raw = do
  (framebufferWidth, framebufferHeight) <- GLFW.getFramebufferSize (rawWindowHandle raw)
  GL.viewport
    GL.$= (GL.Position 0 0, GL.Size (fromIntegral framebufferWidth) (fromIntegral framebufferHeight))
  GL.clearColor GL.$= GL.Color4 0 0 0 1
  GL.clear [GL.ColorBuffer]
  GL.matrixMode GL.$= GL.Projection
  GL.loadIdentity
  GL.ortho 0 (fromIntegral (windowWidth window)) 0 (fromIntegral (windowHeight window)) (-1) 1
  GL.matrixMode GL.$= GL.Modelview 0
  GL.loadIdentity
  GL.blend GL.$= GL.Enabled
  GL.blendFunc GL.$= (GL.SrcAlpha, GL.OneMinusSrcAlpha)

drawShape :: (MonadIO m) => EntityID -> Material -> GL.PrimitiveMode -> [(Float, Float)] -> Access m ()
drawShape e (SolidColor r g b a) mode vertices = do
  Transform (V2 tx ty) (V2 sx sy) rotation <- globalTransform2D e
  liftIO . GL.preservingMatrix $ do
    GL.translate (GL.Vector3 (fromIntegral tx) (fromIntegral ty) 0 :: GL.Vector3 GL.GLfloat)
    GL.rotate (realToFrac rotation :: GL.GLfloat) (GL.Vector3 0 0 1)
    GL.scale (realToFrac sx) (realToFrac sy) (1 :: GL.GLfloat)
    GL.color (GL.Color4 (realToFrac r) (realToFrac g) (realToFrac b) (realToFrac a) :: GL.Color4 GL.GLfloat)
    GL.renderPrimitive mode . forM_ vertices $ \(x, y) ->
      GL.vertex (GL.Vertex2 (realToFrac x) (realToFrac y) :: GL.Vertex2 GL.GLfloat)
