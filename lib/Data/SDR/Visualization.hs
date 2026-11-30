{-# LANGUAGE PatternSynonyms #-}

-- |
-- Module      : Data.SDR.Visualization
-- Description : Render SDRs as arrays of cubes with raylib
-- Copyright   : (c) 2026 Fred Mitchell
-- License     : MIT
--
-- Each bit of an SDR is drawn as a cube:
--
--   * __dark grey__ -- bit off
--   * __white__     -- bit on
--
-- When two SDRs are compared, the bits they share are recoloured:
--
--   * __green__ -- shared bit, as drawn in the /leading/ SDR
--   * __red__   -- shared bit, as drawn in the /following/ SDR
--
-- Bits active in only one of the pair stay white, so the green/red
-- cubes are exactly the overlap and the white cubes are the
-- symmetric difference.
--
-- The module is split into a pure part (roles and layout, cheap to
-- test) and a thin IO part that issues the raylib draw calls. It
-- deliberately does not depend on anything under "Engine", so it can
-- travel with "Data.SDR" if that is split into its own package. The
-- orbit camera mirrors the one in "Engine.NEAT.Visualization.Izhikevich".

module Data.SDR.Visualization
  ( -- * Layout
    Layout (..)
  , nextLayout
  , layoutDims
  , bitCell
    -- * Bit roles (pure)
  , BitRole (..)
  , singleRoles
  , comparisonRoles
    -- * Style
  , VizStyle (..)
  , defaultVizStyle
  , roleColor
  , offGrey
  , onWhite
  , leadGreen
  , followRed
    -- * Geometry
  , bitOffset
  , sdrExtent
  , rowOrigins
    -- * Drawing
  , drawRoles
  , drawSDR
  , drawComparison
  , drawFrame
    -- * Orbit camera
  , OrbitCamera (..)
  , toCamera3D
  , updateOrbit
  , fitDistance
  ) where

import Control.Monad (forM_)
import qualified Data.IntSet as IS
import Raylib.Core (isMouseButtonDown, getMouseDelta, getMouseWheelMove)
import Raylib.Core.Models (drawCube, drawCubeWires)
import Raylib.Types
  ( pattern Vector2
  , Vector3
  , pattern Vector3
  , Color (..)
  , Camera3D (..)
  , CameraProjection (CameraPerspective)
  , MouseButton (MouseButtonRight)
  )
import Data.SDR.Core

--------------------------------------------------------------------------------
-- Layout
--------------------------------------------------------------------------------

-- | How the bits of one SDR are arranged in space.
--
--   * 'Flat'    -- a near-square grid in the XY plane, row-major from the
--                  top-left, like 'bitmapSDR' wrapped into rows.
--   * 'Lattice' -- a near-cubic 3D block, filled x, then y, then z.
data Layout = Flat | Lattice
  deriving (Show, Eq, Enum, Bounded)

nextLayout :: Layout -> Layout
nextLayout l = if l == maxBound then minBound else succ l

-- | Smallest r with r^k >= n (n >= 0, k >= 1). Integer-exact.
ceilRoot :: Int -> Int -> Int
ceilRoot k n
  | n <= 1    = max 1 n
  | otherwise = fixUp (fixDown guess)
  where
    guess    = max 1 (ceiling ((fromIntegral n :: Double) ** (1 / fromIntegral k)))
    fixDown r = if r > 1 && (r - 1) ^ k >= n then fixDown (r - 1) else r
    fixUp   r = if r ^ k < n then fixUp (r + 1) else r

-- | Cells along (x, y, z) used to hold an SDR of width @n@.
layoutDims :: Layout -> Int -> (Int, Int, Int)
layoutDims Flat n =
  let c = ceilRoot 2 n
  in (c, max 1 ((n + c - 1) `div` c), 1)
layoutDims Lattice n =
  let s      = ceilRoot 3 n
      layers = max 1 ((n + s * s - 1) `div` (s * s))
      rows   = if layers == 1 then max 1 ((n + s - 1) `div` s) else s
  in (s, rows, layers)

-- | Integer cell (x, y, z) of bit @i@ in an SDR of width @n@.
bitCell :: Layout -> Int -> Int -> (Int, Int, Int)
bitCell Flat n i =
  let (c, _, _) = layoutDims Flat n
  in (i `mod` c, i `div` c, 0)
bitCell Lattice n i =
  let (s, _, _) = layoutDims Lattice n
  in (i `mod` s, (i `div` s) `mod` s, i `div` (s * s))

--------------------------------------------------------------------------------
-- Roles
--------------------------------------------------------------------------------

-- | What a single cube represents, and therefore its colour.
data BitRole
  = BitOff     -- ^ inactive
  | BitOn      -- ^ active, not part of a highlighted overlap
  | BitLead    -- ^ shared bit, drawn in the leading SDR
  | BitFollow  -- ^ shared bit, drawn in the following SDR
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Roles for one SDR on its own: on/off only. Index i of the result
--   is bit i.
singleRoles :: SDR -> [BitRole]
singleRoles s = [ if IS.member i b then BitOn else BitOff | i <- [0 .. sdrWidth s - 1] ]
  where b = sdrBits s

-- | Roles for a (leading, following) pair. Bits active in both become
--   'BitLead' in the leading SDR and 'BitFollow' in the following one;
--   everything else is 'BitOn' / 'BitOff'. Errors on width mismatch,
--   like the rest of "Data.SDR".
comparisonRoles :: SDR -> SDR -> ([BitRole], [BitRole])
comparisonRoles lead follow = requireSameWidth lead follow
  (paint BitLead lead, paint BitFollow follow)
  where
    shared = IS.intersection (sdrBits lead) (sdrBits follow)
    paint hit s =
      let b = sdrBits s
          role i | IS.member i shared = hit
                 | IS.member i b      = BitOn
                 | otherwise          = BitOff
      in map role [0 .. sdrWidth s - 1]

--------------------------------------------------------------------------------
-- Style
--------------------------------------------------------------------------------

data VizStyle = VizStyle
  { cubeSize    :: !Float  -- ^ edge length of an "on" cube
  , cellPitch   :: !Float  -- ^ centre-to-centre spacing between cells
  , offScale    :: !Float  -- ^ off cubes are drawn at cubeSize * offScale
  , showOff     :: !Bool   -- ^ draw inactive bits at all?
  , offColor    :: !Color
  , onColor     :: !Color
  , leadColor   :: !Color
  , followColor :: !Color
  }

offGrey, onWhite, leadGreen, followRed :: Color
offGrey   = Color 55 55 60 255
onWhite   = Color 255 255 255 255
leadGreen = Color 0 228 48 255
followRed = Color 230 41 55 255

defaultVizStyle :: VizStyle
defaultVizStyle = VizStyle
  { cubeSize    = 0.8
  , cellPitch   = 1.0
  , offScale    = 1.0
  , showOff     = True
  , offColor    = offGrey
  , onColor     = onWhite
  , leadColor   = leadGreen
  , followColor = followRed
  }

roleColor :: VizStyle -> BitRole -> Color
roleColor st BitOff    = st.offColor
roleColor st BitOn     = st.onColor
roleColor st BitLead   = st.leadColor
roleColor st BitFollow = st.followColor

--------------------------------------------------------------------------------
-- Geometry
--------------------------------------------------------------------------------

-- | Position of bit @i@ relative to the centre of its SDR. Row 0 is at
--   the top (+y), so a 'Flat' SDR reads like 'bitmapSDR' from the
--   default camera on +z.
bitOffset :: VizStyle -> Layout -> Int -> Int -> Vector3
bitOffset st lay n i =
  let (dx, dy, dz) = layoutDims lay n
      (cx, cy, cz) = bitCell lay n i
      p            = st.cellPitch
      centre d     = (fromIntegral d - 1) / 2
  in Vector3 ((fromIntegral cx - centre dx) * p)
             ((centre dy - fromIntegral cy) * p)
             ((centre dz - fromIntegral cz) * p)

-- | World-space size (x, y, z) of an SDR of width @n@.
sdrExtent :: VizStyle -> Layout -> Int -> (Float, Float, Float)
sdrExtent st lay n =
  let (dx, dy, dz) = layoutDims lay n
      p            = st.cellPitch
  in (fromIntegral dx * p, fromIntegral dy * p, fromIntegral dz * p)

-- | Centres for @count@ SDRs of width @n@ laid out left to right along
--   x, the whole row centred on the origin.
rowOrigins :: VizStyle -> Layout -> Int -> Int -> [Vector3]
rowOrigins st lay n count =
  let (ex, _, _) = sdrExtent st lay n
      gap        = 4 * st.cellPitch
      step       = ex + gap
      total      = fromIntegral (count - 1) * step
  in [ Vector3 (fromIntegral k * step - total / 2) 0 0 | k <- [0 .. count - 1] ]

--------------------------------------------------------------------------------
-- Drawing (call inside 'Raylib.Util.mode3D')
--------------------------------------------------------------------------------

-- | Draw one SDR's worth of cubes from a precomputed role list
--   (index i = bit i) centred at the given origin.
drawRoles :: VizStyle -> Layout -> Vector3 -> Int -> [BitRole] -> IO ()
drawRoles st lay (Vector3 ox oy oz) n roles =
  forM_ (zip [0 ..] roles) $ \(i, r) -> case r of
    BitOff
      | st.showOff -> cube i (st.cubeSize * st.offScale) st.offColor
      | otherwise  -> pure ()
    _              -> cube i st.cubeSize (roleColor st r)
  where
    cube i sz col = case bitOffset st lay n i of
      Vector3 x y z -> drawCube (Vector3 (ox + x) (oy + y) (oz + z)) sz sz sz col

-- | Draw a single SDR: white = on, dark grey = off.
drawSDR :: VizStyle -> Layout -> Vector3 -> SDR -> IO ()
drawSDR st lay origin s = drawRoles st lay origin (sdrWidth s) (singleRoles s)

-- | Draw a leading and a following SDR at their own origins, with the
--   overlap green in the leader and red in the follower.
drawComparison :: VizStyle -> Layout -> Vector3 -> Vector3 -> SDR -> SDR -> IO ()
drawComparison st lay leadAt followAt lead follow = do
  let (rl, rf) = comparisonRoles lead follow
  drawRoles st lay leadAt   (sdrWidth lead)   rl
  drawRoles st lay followAt (sdrWidth follow) rf

-- | Wire box around an SDR of width @n@ centred at the origin given;
--   handy to mark which SDRs are the leading / following pair.
drawFrame :: VizStyle -> Layout -> Vector3 -> Int -> Color -> IO ()
drawFrame st lay origin n col =
  let (ex, ey, ez) = sdrExtent st lay n
      pad          = st.cellPitch
  in drawCubeWires origin (ex + pad) (ey + pad) (ez + pad) col

--------------------------------------------------------------------------------
-- Orbit camera
--------------------------------------------------------------------------------

data OrbitCamera = OrbitCamera
  { orbitYaw      :: !Float
  , orbitPitch    :: !Float
  , orbitDistance :: !Float
  } deriving (Show, Eq)

cameraFovY :: Float
cameraFovY = 45

toCamera3D :: OrbitCamera -> Camera3D
toCamera3D (OrbitCamera yaw pitch dist) =
  Camera3D
    (Vector3 (dist * cos pitch * sin yaw) (dist * sin pitch) (dist * cos pitch * cos yaw))
    (Vector3 0 0 0)
    (Vector3 0 1 0)
    cameraFovY
    CameraPerspective

-- | Right-drag to orbit, wheel to zoom (multiplicative, so it behaves
--   the same for a 64-bit SDR and a row of 4096-bit ones).
updateOrbit :: OrbitCamera -> IO OrbitCamera
updateOrbit (OrbitCamera yaw pitch dist) = do
  dragging        <- isMouseButtonDown MouseButtonRight
  Vector2 mdx mdy <- getMouseDelta
  wheel           <- getMouseWheelMove
  let sens            = 0.005
      (yaw', pitch')
        | dragging  = (yaw - mdx * sens, clamp (-1.5) 1.5 (pitch - mdy * sens))
        | otherwise = (yaw, pitch)
      dist'           = clamp 2 5000 (dist * (1 - 0.1 * wheel))
  pure (OrbitCamera yaw' pitch' dist')
  where clamp lo hi = max lo . min hi

-- | Camera distance that fits a scene of the given (width, height) in
--   view, with a little margin.
fitDistance :: (Float, Float) -> Float
fitDistance (w, h) =
  let half = tan (cameraFovY * pi / 360)
  in max 5 (1.15 * max (w * 0.6) h / (2 * half))
