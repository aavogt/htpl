{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

import Control.Exception
import Control.Lens
import Control.Monad
import Control.Monad.Trans.State
import Control.Monad.Trans.Writer
import Data.Char
import Data.Foldable
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as M
import Data.List
import qualified Data.Map as MM
import Data.Ord
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Traversable
import GHC.IO.Handle
import Greedy
import Linear
import PyF
import SegLerp
import System.IO
import Test.QuickCheck
import Text.Printf

default ([], Integer)

-- 1. fiducial c-shapes between the tape
-- 220x220 build plate
-- 48 mm wide tape
-- => 4.5 tapes,
-- or 28 mm gap total, across 3 gaps = 9 mm between tapes
fiducialCS :: Cmds
fiducialCS = fiducialC =<< [0 .. 2]

wtape = 50

dx = 5

-- bressman vs. douglas-peucker

paperClamp :: Cmds
paperClamp =
  let w = 0.8
   in let ?z0 = 0.28
       in let ?mkE = \d -> d * w * ?z0 / (pi * 1.75 ^ 2 / 4)
           in drawFrom 5 do
                linel (V2 5 (-5))
                hlinel 5
                liner (V2 (-5) 5)
                vliner 5

fiducialC :: Int -> Cmds
fiducialC n =
  let ?z0 = h
      ?mkE = \d -> d * w * h / (pi * 1.75 ^ 2 / 4)
   in drawFrom (px 0) do
        vliner dy
        hlinel (dx - w)
        vlinel dy
        newAbs (px 220)
        vliner (-dy)
        hlinel (dx - w)
        vlinel (-dy)
  where
    px = V2 (wtape + (wtape + dx) * fromIntegral n)
    dy = 50
    w = 0.3
    h = 0.20

drawFrom :: (_) => V2 Double -> M -> Cmds
drawFrom p0 cmds = Seq.fromList $ map (Right . extend) $ cmds `execState` [[p0]]

-- TODO: Either String (Seq (V2 Double)) instead?
type M = State [Seq (V2 Double)] ()

-- | horizontal or veritical lines adding on to the left or right end of the Seq
-- needs a change of state  [Seq (V2 Double)]
vlinel, hlinel, vliner, hliner :: Double -> M
vlinel d = _head %= \(q :< qs) -> (q & _y +~ d) :< q :< qs
hlinel d = _head %= \(q :< qs) -> (q & _x +~ d) :< q :< qs
vliner d = _head %= \(qs :> q) -> qs :> q :> (q & _y +~ d)
hliner d = _head %= \(qs :> q) -> qs :> q :> (q & _x +~ d)

linel, liner :: V2 Double -> M
linel dv = _head %= \(q :< qs) -> (q + dv) :< q :< qs
liner dv = _head %= \(qs :> q) -> qs :> q :> (q + dv)

newAbs, newRell, newRelr :: V2 Double -> M
newAbs p = modify ([p] :)
newRell p = do
  ~(Just q) <- preuse (_head . _head)
  modify ([p + q] :)
newRelr p = do
  ~(Just q) <- preuse (_head . _last)
  modify ([p + q] :)

type Seg = Seq (V4 Double)

type Cmd = Either String Seg

type Cmds = Seq Cmd

transposed :: (V2 (V2 Double) -> Cmds) -> V2 (V2 Double) -> Cmds
transposed f (V2 (V2 x0 y0) (V2 x1 y1)) =
  f (V2 (V2 y0 x0) (V2 y1 x1))
    <&> _Right . traversed . _xy %~ \(V2 a b) -> V2 b a

osf' ni nj bb = transposed (osf ni nj) bb

osf :: (_) => Int -> Int -> V2 (V2 Double) -> Cmds
osf ni nj (V2 (V2 x0 y0) (V2 x1 y1)) =
  [V2 x0 y0, V2 x0 y1]
    :< ( Seq.fromList
           [ [V2 x (max y0 (ya - dy * ?expand)), V2 x (min y1 (yb + dy * ?expand))]
             | (x, parity) <- seqLeni ni x0 x1 `zip` cycle [id, drop 1],
               [ya, yb] <- dropEveryOther $ parity $ subsequencesLen 2 $ seqLen nj y0 y1,
               let dy = yb - ya
           ]
           :> [V2 x1 y0, V2 x1 y1]
       )
    <&> Right . extendDoubleBack 5

dropEveryOther (x : y : xs) = x : dropEveryOther xs
dropEveryOther [x] = [x]
dropEveryOther _ = []

subsequencesLen :: Int -> [a] -> [[a]]
subsequencesLen n = takeWhile ((== n) . length) . map (take n) . tails

-- | seqLeni n a b gives n equally spaced interior points on [a .. b]
seqLeni :: Int -> Double -> Double -> [Double]
seqLeni n a b = take n $ drop 1 $ iterate (delta +) a
  where
    delta = (b - a) / fromIntegral (n + 1)

-- | seqLen n a b gives n equally spaced points including a,b
seqLen :: Int -> Double -> Double -> [Double]
seqLen n a b = take n $ iterate (delta +) a
  where
    delta = (b - a) / fromIntegral (n - 1)

-- | @extendDoubleBack n seg@ turn a 2d segment into multiple passes (back and forth) at heights ?z0, 2* ?z0 ... n * ?z0
extendDoubleBack :: (_) => Int -> Seq (V2 Double) -> Seq (V4 Double)
extendDoubleBack n seg = mconcat $ zipWith (\i s -> let ?z0 = fromIntegral i * ?z0 in extend s) [1 .. n] $ iterate Seq.reverse seg

-- | @pyramids nabove treadLens seg@
--
-- @nabove@ the number of lines that will be straight above the pyramid
--
-- @treadLens@ the lengths that define the pyramids: the first number is the very bottom (ie. distance between pyramids)
--
-- @seg@ the path to build the wal along
--
-- what about the inverse of the pyramid?
pyramids :: (_) => Double -> Int -> [Double] -> Seq (V2 Double) -> [Seq (V4 Double)]
pyramids phase nabove (tl0 : treadLens) seg =
  filter
    (not . nearZero . segLen) -- should be unnecessary?
    [ let ?z0 = j * ?z0
       in let a = clamp (0, sl) (tl0 * k)
              b = clamp (0, sl) (tl0 * k + treadLen)
              c = clamp (0, sl) (tl0 * (k + 1))
           in -- this formula still isn't right I have to draw the picture
              extend $ if d then draw a b else draw b c
      | (j, treadLen) <- [1 ..] `zip` treadLens,
        d <- [False ..],
        k <- [0 .. ceiling (sl / treadLen / 2)] <&> (* 2) . fromIntegral
    ]
  where
    sl = segLen seg
    draw = segLerp seg

-- | add Z and E (relative) coordinates
extend :: (?mkE :: Double -> Double, ?z0 :: Double) => Seq (V2 Double) -> Seq (V4 Double)
extend (V2 x y :< segs) = Seq.scanl f (V4 x y ?z0 0) segs
  where
    f q p = p'
      where
        e = ?mkE $ distance (q ^. _xy) p
        p' = q & _xy .~ p & _w .~ e

-- | greedily reorient segments
-- except I am going to double (n-fold) back, so the
opt1 :: [Seg] -> [Seg]
opt1 (x@(xx :< (_ :> xy)) : y : ys) = x : opt1 (reorient y : ys)
  where
    reorient absb@(a :< (bs :> b))
      | distance a xy <= distance b xy = absb
      | otherwise = over (partsOf (traversed . _xy)) reverse absb
opt1 x = x

-- | A greedily algorithm that picks the closest segment end
-- for the next extrusion line. Only xy-coordinates are reversed,
-- so if the Seg doubles back ('extendDoubleBack')
opt :: Cmds -> Cmds
opt cmds = cmds & partsOf (traversed . _Right) %~ minTravel_
  where
    minTravel_ ps = map falseRev $ minTravel d ps (True, [0, 0])
      where
        falseRev (b, s) | b = s | otherwise = s & partsOf (traversed . _xy) %~ reverse

        pickL (b, s) | b = s ^?! _head | otherwise = s ^?! _last
        pickR (b, s) | b = s ^?! _last | otherwise = s ^?! _head
        d p q = (pickR p ^. _xy) `distance` (pickL q ^. _xy)

render :: Cmds -> IO ()
render (Right (V4 ax ay az ae :< rest) :< xs) = do
  -- retraction?
  printf "G0 X%f Y%f Z%f E%f\n" ax ay az ae
  for_ rest \(V4 bx by bz be) ->
    printf "G1 X%f Y%f Z%f E%f\n" bx by bz be
  render xs
render (Left x :< xs) = putStrLn x >> render xs
render [] = return ()

comment = putStrLn . ("; " ++)

withStdoutTo :: FilePath -> IO a -> IO a
withStdoutTo fp action =
  withFile fp WriteMode $ \h ->
    bracket (hDuplicate stdout) hClose $ \old -> do
      hFlush stdout
      hDuplicateTo h stdout
      finally action (hFlush stdout >> hDuplicateTo old stdout)

-- | TODO:
-- 1. tpu?
-- 2. reduce warping: pause between layers, more fan, curved lines (gyroid)?
-- 2.1. is my current data structure okay?
-- 3. ironing? finish router, and then have a paper cutting pass prior to filling
-- 4. corner clamps: redo fiducialCS to put 8.5" wide corners, pause, then
-- 5. drawbridges
-- 6. diagrams type abstraction? Envelope,
main = withStdoutTo "osf.gcode" do
  comment "Offset strip fin"
  T.putStrLn $ prime 60 210

  let ?z0 = 0.28
      ?expand = 0.1
  let ?mkE =
        let a0 = (pi * 1.75 ^ 2 / 4)
            a1 = 0.8 * ?z0
            fac = a1 / a0
         in (* fac)

  render fiducialCS
  comment "Fiducial done"

  let reps = 1
  let b = 5
  let vs :: Cmds
      vs = execWriter $ for (concat (replicate reps [0 .. 3]) `zip` (cycle [osf 4 8, osf' 18 4] `zip` cycle [0, b])) \(i, (f, b)) -> do
        when (i == 0) $ tell [Left "M0 put tape down"]
        tell $ f (V2 (V2 ((wtape + dx) * i - b / 2) (5 + b)) (V2 ((wtape + dx) * i + wtape + b / 2) (215 - b)))

  render $ opt vs

  T.putStrLn end

prime :: Double -> Double -> Text
prime bed nozzle =
  [fmt|
M140 S{bed}
M105
M190 S{bed}
M104 S{nozzle}
M105
M109 S{nozzle}
M201 X500.00 Y500.00 Z100.00 E5000.00 ;Setup machine max acceleration
M203 X500.00 Y500.00 Z10.00 E50.00 ;Setup machine max feedrate
M204 P500.00 R1000.00 T500.00 ;Setup Print/Retract/Travel acceleration
M205 X8.00 Y8.00 Z0.40 E5.00 ;Setup Jerk
M220 S100 ;Reset Feedrate
M221 S100 ;Reset Flowrate

G28 ;Home

G92 E0 ;Reset Extruder
; G1 Z2.0 F3000 ;Move Z Axis up
; G1 X10.1 Y20 Z0.28 F5000.0 ;Move to start position
; G1 X10.1 Y200.0 Z0.28 F1500.0 E15 ;Draw the first line
; G1 X10.4 Y200.0 Z0.28 F5000.0 ;Move to side a little
; G1 X10.4 Y20 Z0.28 F1500.0 E30 ;Draw the second line
; G92 E0 ;Reset Extruder
; G1 Z2.0 F3000 ;Move Z Axis up

G92 E0
G92 E0
G1 F2700 E-2
; M107 ; no fan
M106 S128
M83 ; E relative
  |]

end =
  [fmt|
G91 ;Relative positioning
G1 E-2 F2700 ;Retract a bit
G1 E-2 Z0.2 F2400 ;Retract and raise Z
; G1 X5 Y5 F3000 ;Wipe out
G1 Z10 ;Raise Z more
G90 ;Absolute positioning

G1 X0 Y0 ;Present print
M106 S0 ;Turn-off fan
M104 S0 ;Turn-off hotend
M140 S0 ;Turn-off bed
M84 X Y E ;Disable all steppers but Z

M82 ;absolute extrusion mode
|]
