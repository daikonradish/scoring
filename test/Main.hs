module Main where

import BinaryClassification ( accuracyScore, confusionMetrics, f1Score, precisionScore, recallScore, rocAucScore )
import Regression ( maeScore, mapeScore, mseScore )

import qualified BinaryTestCases as BTC
import qualified RegressionTestCases as RTC

import Test.HUnit
import Control.Monad ( unless )

fiveDecimalPlaces :: Double 
fiveDecimalPlaces = 0.00001

threeDecimalPlaces :: Double
threeDecimalPlaces =  0.001

assertAlmostEqual :: String -- ^ The message prefix 
                  -> Double  -- ^ The maximum difference between expected and actual
                  -> Double  -- ^ The expected value
                  -> Double  -- ^ The actual value
                  -> Assertion
assertAlmostEqual preface tolerance expected actual =
  unless (abs (expected - actual) < tolerance) (assertFailure msg)
 where msg = (if null preface then "" else preface ++ "\n") ++
             "expected: " ++ show expected ++ "\n but got: " ++ show actual


binaryTests :: Test
binaryTests = test 
    [ assertAlmostEqual 
        "Test accuracy for simple case"
        fiveDecimalPlaces
        0.6666666666
        (accuracyScore BTC.simpleActual BTC.simplePredicted)
    , assertAlmostEqual
        "Accuracy of something with itself should be 100%"
        fiveDecimalPlaces
        1 
        (accuracyScore BTC.pdIrisActual BTC.pdIrisActual)
    , assertEqual
        "TP, FP, FN, TN of simple case"
        (2, 1, 1, 2)
        (confusionMetrics BTC.simpleActual BTC.simplePredicted)
    , assertEqual
        "TN, FP, FN, TP of pd Iris case"
        (22, 3, 8, 17)
        (confusionMetrics BTC.pdIrisActual BTC.pdIrisPredicted)
    , assertAlmostEqual
        "Precision of pd Iris"
        threeDecimalPlaces
        0.85 
        (precisionScore BTC.pdIrisActual BTC.pdIrisPredicted)
    , assertAlmostEqual
        "Recall of pd Iris"
        threeDecimalPlaces
        0.68
        (recallScore BTC.pdIrisActual BTC.pdIrisPredicted)
    , assertAlmostEqual
        "F1 of pd Iris"
        threeDecimalPlaces
        0.75555556
        (f1Score BTC.pdIrisActual BTC.pdIrisPredicted)
    , assertAlmostEqual
        "ROC AUC of pd Iris"
        threeDecimalPlaces
        0.9
        (rocAucScore BTC.pdIrisActual BTC.pdIrisProbs)
    , assertAlmostEqual
        "ROC AUC of complicated case"
        threeDecimalPlaces
        0.7869363929146538
        (rocAucScore BTC.complicatedActual BTC.complicatedProbs)
    ]

regressionTests :: Test
regressionTests = test
    [ assertAlmostEqual
        "MSE of true vs pred"
        fiveDecimalPlaces
        1.0
        (mseScore RTC.pdYActual RTC.pdYPred)
    ,  assertAlmostEqual
        "MAE of true vs pred"
        fiveDecimalPlaces
        1.0
        (maeScore RTC.pdYActual RTC.pdYPred)
    , assertAlmostEqual
        "MAPE of true vs pred"
        fiveDecimalPlaces
        2.0000000089584112e9
        (mapeScore RTC.pdYActual RTC.pdYPred)
    ]

allTests :: Test
allTests = TestList
    [ TestLabel "Binary Classification Tests" binaryTests
    , TestLabel "Regression Tests" regressionTests
    ]

main :: IO Counts
main = do
    runTestTT allTests