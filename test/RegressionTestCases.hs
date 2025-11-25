module RegressionTestCases where

import Data.Vector.Unboxed as VU

-- these are lifted from https://github.com/scikit-learn/scikit-learn/blob/e1fad51086a819418de3eb3a4feb08d4142d26bf/sklearn/metrics/tests/test_regression.py#L38
pdYActual :: VU.Vector Double
pdYActual = VU.fromList [0.0..49.0]

pdYPred :: VU.Vector Double
pdYPred = VU.map (+ 1.0) pdYActual
