module Discretize where

import Linear

-- | TODO be somewhat informed by bounds on the function's derivatives.
-- max f'' * h might be an upper bound on the error? So h should be proportional to 1/f''
discretize ::
  (Metric f, Floating a) =>
  -- | required points
  [a] ->
  -- | subdivide (how should it be anything but the midpoint if it can't reuse `f a` values?
  (a -> a -> a) ->
  -- | close enough?
  (f a -> f a -> Bool) ->
  (a -> f a) ->
  [(a, f a)]
discretize p0 sdiv ok f = refine $ p0 `zip` map f p0
  where
    refine ((s, x) : (t, y) : xs) =
      let u = sdiv s t
          z = f u
       in if lerp ((s - u) / (s - t)) x y `ok` z
            then refine ((t, y) : xs)
            else refine ((s, x) : (u, z) : (t, y) : xs)
    refine xs = xs
