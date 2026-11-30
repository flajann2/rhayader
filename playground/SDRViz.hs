{-# LANGUAGE PatternSynonyms #-}

{-|
Module      : SDRViz
Description : Interactive 3D view of SDRs and their overlaps
Copyright   : (c) 2026 Fred Mitchell
License     : MIT
Maintainer  : fred.mitchell@atomlogik.de

Generates a family of SDRs with a controlled amount of overlap and
draws them as arrays of cubes (see "Data.SDR.Visualization").

Generation modes:

  * chain       -- SDR k+1 shares exactly @overlap@ bits with SDR k
                   (a drifting sequence: overlap decays with distance)
  * anchor      -- every SDR shares exactly @overlap@ bits with SDR 0
  * independent -- uniform random SDRs; overlap is whatever chance gives

Run with --help for the command-line options. Everything set on the
command line can also be changed live with the sliders and keys.
-}

module Main (main) where

import Control.Monad (when, unless, forM_)
import Data.IORef
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Numeric (showFFloat)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.Random (mkStdGen)
import Text.Read (readMaybe)

import Raylib.Core (clearBackground, isKeyPressed)
import Raylib.Core.Text (drawText, drawFPS)
import Raylib.Types
  ( pattern Rectangle
  , Color (..)
  , KeyboardKey (..)
  )
import Raylib.Util (whileWindowOpen0, withWindow, drawing, mode3D)
import Raylib.Util.GUI (guiSlider, guiButton, guiLabel, guiLoadStyleDefault)

import Data.SDR
import Data.SDR.Visualization

--------------------------------------------------------------------------------
-- Parameters
--------------------------------------------------------------------------------

data Mode = Chain | Anchor | Independent
  deriving (Show, Eq, Enum, Bounded)

nextMode :: Mode -> Mode
nextMode m = if m == maxBound then minBound else succ m

data Params = Params
  { pWidth   :: !Int     -- ^ n, bits per SDR
  , pActive  :: !Int     -- ^ w, active bits per SDR
  , pCount   :: !Int     -- ^ how many SDRs
  , pOverlap :: !Double  -- ^ target shared fraction of w, 0..1
  , pMode    :: !Mode
  , pSeed    :: !Int
  , pLayout  :: !Layout
  } deriving (Show, Eq)

defaultParams :: Params
defaultParams = Params
  { pWidth   = 1024
  , pActive  = 20      -- ~2% sparsity
  , pCount   = 4
  , pOverlap = 0.5
  , pMode    = Chain
  , pSeed    = 42
  , pLayout  = Flat
  }

minWidth, maxWidth, maxCount :: Int
minWidth = 16
maxWidth = 8192
maxCount = 12

-- | Keep parameters in range. w <= n/2 guarantees there are always
--   enough fresh bits outside the base SDR to hit any overlap target.
sanitize :: Params -> Params
sanitize p =
  let n = clampI minWidth maxWidth p.pWidth
      w = clampI 1 (n `div` 2) p.pActive
  in p { pWidth   = n
       , pActive  = w
       , pCount   = clampI 2 maxCount p.pCount
       , pOverlap = max 0 (min 1 p.pOverlap)
       }

clampI :: Int -> Int -> Int -> Int
clampI lo hi = max lo . min hi

-- | Target overlap in bits, k = round (overlap * w).
overlapBits :: Params -> Int
overlapBits p = round (p.pOverlap * fromIntegral p.pActive)

--------------------------------------------------------------------------------
-- Command line
--------------------------------------------------------------------------------

usage :: String
usage = unlines
  [ "playground-sdr-viz [options]"
  , ""
  , "  --width N      bits per SDR                (default 1024, " ++ show minWidth ++ ".." ++ show maxWidth ++ ")"
  , "  --active W     active bits per SDR         (default 20, at most N/2)"
  , "  --count C      number of SDRs              (default 4, 2.." ++ show maxCount ++ ")"
  , "  --overlap P    target overlap, % of W      (default 50)"
  , "  --mode M       chain | anchor | independent (default chain)"
  , "  --seed S       RNG seed                    (default 42)"
  , "  --layout L     flat | lattice              (default flat)"
  , ""
  , "Keys: Space = new seed  M = mode  L = layout  C = compare on/off"
  , "      P = pair only  O = show/hide off bits  F = fit camera"
  , "      Up/Down = leading SDR  Left/Right = following SDR"
  , "      Right-drag = orbit  Wheel = zoom"
  ]

parseArgs :: Params -> [String] -> Either String Params
parseArgs p [] = Right p
parseArgs _ (h : _) | h `elem` ["-h", "--help"] = Left ""
parseArgs _ [flag] = Left ("missing value for " ++ flag)
parseArgs p (flag : val : rest) = case flag of
  "--width"   -> num (\v -> p { pWidth = v })
  "--active"  -> num (\v -> p { pActive = v })
  "--count"   -> num (\v -> p { pCount = v })
  "--seed"    -> num (\v -> p { pSeed = v })
  "--overlap" -> case readMaybe val :: Maybe Double of
                   Just v  -> parseArgs (p { pOverlap = v / 100 }) rest
                   Nothing -> bad
  "--mode"    -> case val of
                   "chain"       -> parseArgs (p { pMode = Chain }) rest
                   "anchor"      -> parseArgs (p { pMode = Anchor }) rest
                   "independent" -> parseArgs (p { pMode = Independent }) rest
                   _             -> bad
  "--layout"  -> case val of
                   "flat"    -> parseArgs (p { pLayout = Flat }) rest
                   "lattice" -> parseArgs (p { pLayout = Lattice }) rest
                   _         -> bad
  _           -> Left ("unknown option " ++ flag)
  where
    bad = Left ("bad value for " ++ flag ++ ": " ++ val)
    num :: (Int -> Params) -> Either String Params
    num f = maybe bad (\v -> parseArgs (f v) rest) (readMaybe val)

--------------------------------------------------------------------------------
-- Pattern generation (pure, deterministic in the seed)
--------------------------------------------------------------------------------

generatePatterns :: Params -> [SDR]
generatePatterns p = s0 : go (p.pCount - 1) s0 g1
  where
    (s0, g1) = floydSample p.pWidth p.pActive (mkStdGen p.pSeed)
    k        = overlapBits p
    go 0 _ _ = []
    go m prev g =
      let (s, g') = case p.pMode of
            Chain       -> deriveOverlapping prev k g
            Anchor      -> deriveOverlapping s0 k g
            Independent -> floydSample p.pWidth p.pActive g
      in s : go (m - 1 :: Int) s g'

--------------------------------------------------------------------------------
-- App
--------------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case parseArgs defaultParams args of
    Left ""  -> putStr usage >> exitSuccess
    Left err -> putStrLn err >> putStr usage >> exitFailure
    Right p  -> run (sanitize p)

-- | Distance that frames the current row of SDRs.
fitFor :: Params -> Bool -> Float
fitFor p pairOnly =
  let shown         = if pairOnly then 2 else p.pCount
      (ex, ey, _)   = sdrExtent defaultVizStyle p.pLayout p.pWidth
      gap           = 4 * defaultVizStyle.cellPitch
  in fitDistance (fromIntegral shown * (ex + gap), ey)

run :: Params -> IO ()
run p0 = withWindow 2560 1600 "Rhayader -- SDR Visualization" 60 $ \_ -> do
  guiLoadStyleDefault

  paramsRef  <- newIORef p0
  sdrsRef    <- newIORef (generatePatterns p0)
  leadRef    <- newIORef (0 :: Int)
  followRef  <- newIORef (1 :: Int)
  compareRef <- newIORef True
  pairRef    <- newIORef False
  showOffRef <- newIORef True
  orbitRef   <- newIORef (OrbitCamera 0 0.25 (fitFor p0 False))

  -- Slider state lives as Floats; it is rounded into Params each frame.
  widthF   <- newIORef (fromIntegral p0.pWidth :: Float)
  activeF  <- newIORef (fromIntegral p0.pActive :: Float)
  countF   <- newIORef (fromIntegral p0.pCount :: Float)
  overlapF <- newIORef (realToFrac (p0.pOverlap * 100) :: Float)

  let pressed k f = isKeyPressed k >>= \b -> when b f
      bumpSeed    = modifyIORef' paramsRef (\p -> p { pSeed = p.pSeed + 1 })
      cycleMode   = modifyIORef' paramsRef (\p -> p { pMode = nextMode p.pMode })
      cycleLayout = modifyIORef' paramsRef (\p -> p { pLayout = nextLayout p.pLayout })
      refit       = do
        p  <- readIORef paramsRef
        po <- readIORef pairRef
        modifyIORef' orbitRef (\o -> o { orbitDistance = fitFor p po })

  whileWindowOpen0 $ do
    ----------------------------------------------------------------- input
    pressed KeySpace bumpSeed
    pressed KeyM     cycleMode
    pressed KeyL     (cycleLayout >> refit)
    pressed KeyC     (modifyIORef' compareRef not)
    pressed KeyP     (modifyIORef' pairRef not >> refit)
    pressed KeyO     (modifyIORef' showOffRef not)
    pressed KeyF     refit

    count0 <- pCount <$> readIORef paramsRef
    let wrap i = i `mod` count0
    pressed KeyUp    (modifyIORef' leadRef   (wrap . subtract 1))
    pressed KeyDown  (modifyIORef' leadRef   (wrap . (+ 1)))
    pressed KeyLeft  (modifyIORef' followRef (wrap . subtract 1))
    pressed KeyRight (modifyIORef' followRef (wrap . (+ 1)))

    -- Fold this frame's slider values into the parameters; regenerate
    -- only if something actually changed.
    old <- readIORef paramsRef
    wF  <- readIORef widthF
    aF  <- readIORef activeF
    cF  <- readIORef countF
    oF  <- readIORef overlapF
    let new = sanitize old { pWidth   = round wF
                           , pActive  = round aF
                           , pCount   = round cF
                           , pOverlap = realToFrac oF / 100 }
    writeIORef paramsRef new
    when (patternKey new /= patternKey old) $
      writeIORef sdrsRef (generatePatterns new)
    when (new.pWidth /= old.pWidth || new.pCount /= old.pCount) refit
    -- keep the pair inside [0, count)
    modifyIORef' leadRef   (`mod` new.pCount)
    modifyIORef' followRef (`mod` new.pCount)

    p        <- readIORef paramsRef
    sdrs     <- readIORef sdrsRef
    lead     <- readIORef leadRef
    follow   <- readIORef followRef
    compareOn <- readIORef compareRef
    pairOnly <- readIORef pairRef
    showOffs <- readIORef showOffRef
    orbit    <- readIORef orbitRef >>= updateOrbit
    writeIORef orbitRef orbit

    let style    = defaultVizStyle
                     { showOff  = showOffs
                     , offScale = if p.pLayout == Lattice then 0.3 else 1.0 }
        lay      = p.pLayout
        n        = p.pWidth
        indexed  = zip [0 :: Int ..] sdrs
        sdrAt i  = fromMaybe (emptySDR n) (lookup i indexed)
        leadS    = sdrAt lead
        followS  = sdrAt follow
        isPair   = compareOn && lead /= follow
        shown    = if pairOnly then [(lead, leadS), (follow, followS)] else indexed
        origins  = rowOrigins style lay n (length shown)
        actualK  = overlap leadS followS
        pairRoles = comparisonRoles leadS followS

    ------------------------------------------------------------------ draw
    drawing $ do
      clearBackground (Color 18 22 30 255)
      mode3D (toCamera3D orbit) $ do
        forM_ (zip origins shown) $ \(at, (i, s)) -> do
          let roles
                | isPair && i == lead   = fst pairRoles
                | isPair && i == follow = snd pairRoles
                | otherwise             = singleRoles s
          drawRoles style lay at n roles
          when (isPair && i == lead)   $ drawFrame style lay at n leadGreen
          when (isPair && i == follow) $ drawFrame style lay at n followRed

      -- Header
      drawText "SDR Visualization -- grey = off, white = on, green/red = overlap (leading/following)" 20 20 24 onWhite
      drawText "Right-drag orbit * Wheel zoom * Space new seed * M mode * L layout * C compare * P pair only * O off bits * F fit" 20 50 18 (Color 200 200 220 255)
      drawText "Up/Down = leading SDR    Left/Right = following SDR    (SDRs are numbered left to right from 0)" 20 75 18 (Color 200 200 220 255)
      drawFPS 20 100

      -- Generation sliders
      guiLabel (Rectangle 20 130 360 20) "Generation"
      (_, wF') <- guiSlider (Rectangle 110 155 260 20) (Just "width")
                    (Just (show p.pWidth ++ " bits")) wF
                    (fromIntegral minWidth) (fromIntegral maxWidth)
      writeIORef widthF wF'
      (_, aF') <- guiSlider (Rectangle 110 185 260 20) (Just "active")
                    (Just (show p.pActive ++ "  (" ++ pct (sparsity leadS) ++ ")"))
                    aF 1 (fromIntegral (max 2 (min 512 (n `div` 2))))
      writeIORef activeF aF'
      (_, cF') <- guiSlider (Rectangle 110 215 260 20) (Just "count")
                    (Just (show p.pCount)) cF 2 (fromIntegral maxCount)
      writeIORef countF cF'
      (_, oF') <- guiSlider (Rectangle 110 245 260 20) (Just "overlap")
                    (Just (show (overlapBits p) ++ " bits  (" ++ show (round oF :: Int) ++ "%)"))
                    oF 0 100
      writeIORef overlapF oF'

      modeClicked <- guiButton (Rectangle 20 280 170 30) (Just ("Mode: " ++ show p.pMode))
      when modeClicked cycleMode
      layClicked  <- guiButton (Rectangle 200 280 170 30) (Just ("Layout: " ++ show p.pLayout))
      when layClicked (cycleLayout >> refit)
      seedClicked <- guiButton (Rectangle 20 320 170 30) (Just ("New seed (" ++ show p.pSeed ++ ")"))
      when seedClicked bumpSeed
      fitClicked  <- guiButton (Rectangle 200 320 170 30) (Just "Fit camera")
      when fitClicked refit

      -- Comparison readout
      let line y txt col = drawText txt 20 y 18 col
          dim = Color 200 200 220 255
      line 370 ("Leading  #" ++ show lead) leadGreen
      line 395 ("Following #" ++ show follow) followRed
      if lead == follow
        then line 420 "Leading and following are the same SDR -- pick two different ones." dim
        else do
          line 420 ("Overlap: " ++ show actualK ++ " / " ++ show p.pActive
                    ++ "   target " ++ show (overlapBits p)
                    ++ "   Jaccard " ++ f3 (jaccard leadS followS)
                    ++ "   Hamming " ++ show (hammingDistance leadS followS)) dim
          line 445 ("Chance overlap of two random SDRs: "
                    ++ f3 (fromIntegral (p.pActive * p.pActive) / fromIntegral n :: Double)) dim
      unless compareOn $ line 470 "Compare is off (C)" dim
      line 495 ("Overlap with predecessor: " ++ neighbourOverlaps sdrs) dim
      line 520 ("Overlap with #0:          " ++ anchorOverlaps sdrs) dim
  where
    -- Everything that determines the generated patterns (all but layout).
    patternKey :: Params -> (Int, Int, Int, Int, Mode, Int)
    patternKey q = (q.pWidth, q.pActive, q.pCount, overlapBits q, q.pMode, q.pSeed)
    f3 :: Double -> String
    f3 x = showFFloat (Just 3) x ""
    pct :: Double -> String
    pct x = showFFloat (Just 2) (x * 100) "%"
    neighbourOverlaps ss = intercalate " " [ show (overlap a b) | (a, b) <- zip ss (drop 1 ss) ]
    anchorOverlaps ss = case ss of
      (s0 : rest) -> intercalate " " [ show (overlap s0 b) | b <- rest ]
      []          -> ""
