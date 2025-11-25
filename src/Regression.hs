module Regression where

import Data.Vector.Unboxed as VU

mseScore :: VU.Vector Double -> VU.Vector Double -> Double
mseScore actual predicted = 
    let sse = VU.sum $ VU.map (\ x -> x * x) $ VU.zipWith (-) actual predicted
    in sse / fromIntegral (VU.length actual)

rmseScore ::  VU.Vector Double -> VU.Vector Double -> Double
rmseScore actual predicted = sqrt $ mseScore actual predicted

maeScore :: VU.Vector Double -> VU.Vector Double -> Double
maeScore actual predicted = 
    let sae = VU.sum $ VU.map abs $ VU.zipWith (-) actual predicted
    in sae / fromIntegral (VU.length actual)

{-
The Scikit-Learn implementation does some smoothing away from zero to
prevent division by zero error. They do some clever machine level
interrogation to find the smallest floating point number available
on the computer, but since we can't do this without becoming impure in
Haskell, I haven't bothered to reproduce that. Point is, _please_ do not
use MAPE if your predicted values are sufficiently close to zero. 
https://github.com/scikit-learn/scikit-learn/blob/92c1650c08b196bbe24df0165b4958c65670476d/sklearn/metrics/_regression.py#L492
-}
mapeScore :: VU.Vector Double -> VU.Vector Double -> Double
mapeScore actual predicted = 
    let epsilon = 1e-9
        absActual = VU.map (\ x -> max (abs x) epsilon) actual
        spe = VU.sum $ VU.zipWith3 (\ x y z -> abs (x - y) / z) actual predicted absActual
    in 100.0 * spe / fromIntegral (VU.length actual)