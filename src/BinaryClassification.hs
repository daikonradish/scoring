module BinaryClassification where

import Data.Vector.Unboxed as VU


accuracyScore :: VU.Vector Int -> VU.Vector Int -> Double
accuracyScore actual predicted =  fromIntegral correct / fromIntegral (VU.length actual)
    where
        correct = VU.sum $ VU.zipWith (\ x y -> if x == y then 1 :: Int else 0) actual predicted

precisionScore :: VU.Vector Int -> VU.Vector Int -> Double
precisionScore actual predicted = 
    let (_, fp, _, tp) = confusionMetrics actual predicted
    in fromIntegral tp / fromIntegral (tp + fp)

recallScore :: VU.Vector Int -> VU.Vector Int -> Double
recallScore actual predicted = 
    let (_, _, fn, tp) = confusionMetrics actual predicted
    in fromIntegral tp / fromIntegral (tp + fn)

f1Score :: VU.Vector Int -> VU.Vector Int -> Double
f1Score actual predicted =
    let (_, fp, fn, tp) = confusionMetrics actual predicted
        precision = fromIntegral tp / fromIntegral (tp + fp)
        recall = fromIntegral tp / fromIntegral (tp + fn)
        in 2 * (precision * recall) / (precision + recall)

rocCurve :: VU.Vector Int -> VU.Vector Double -> VU.Vector (Double, Double)
rocCurve actual probs =
    let defaultNumSamps = 500
    in VU.generate 
           defaultNumSamps
           (\ i -> computeTPRFPRWithPadding i defaultNumSamps actual probs)

rocAucScore :: VU.Vector Int -> VU.Vector Double -> Double
rocAucScore actual probs =
    let roc = rocCurve actual probs
    in trapezoidRule roc

confusionMetrics :: VU.Vector Int -> VU.Vector Int -> (Int, Int, Int, Int)
confusionMetrics actual predicted = 
    VU.foldr 
        go
        (0,0,0,0)
        (VU.zip actual predicted)
        where 
            go :: (Int, Int) -> (Int, Int, Int, Int) ->  (Int, Int, Int, Int) 
            go (1, 1) (tn, fp, fn, tp) = (tn, fp, fn, tp + 1)
            go (1, 0) (tn, fp, fn, tp) = (tn, fp, fn + 1, tp)
            go (0, 1) (tn, fp, fn, tp) = (tn, fp + 1, fn, tp)
            go (0, 0) (tn, fp, fn, tp) = (tn + 1, fp, fn, tp)
            go _ _                     = error "You should only have 0s and 1s."


-- tpr = tp / tp + fn
-- fpr = fp / fp + tn 
computeTPRFPR :: Int -> Int -> VU.Vector Int -> VU.Vector Double -> (Double, Double)
computeTPRFPR nthObs nObs actual probs = 
    let threshold = 1.0 - fromIntegral nthObs * (1 / fromIntegral nObs)
        predicted = VU.generate (VU.length probs) (\ i -> if probs VU.! i > threshold then 1 else 0)
        (tn, fp, fn, tp) = confusionMetrics actual predicted
        tpr = fromIntegral tp / fromIntegral (tp + fn)
        fpr = fromIntegral fp / fromIntegral (fp + tn)
    in (tpr, fpr)


-- We need to ensure that we pad to (0, 0) and (1, 1)
-- Since the bottom left value of the ROC is always (0,0)
-- as well as the top right value of the ROC is always (1, 1)
computeTPRFPRWithPadding :: Int -> Int -> VU.Vector Int -> VU.Vector Double -> (Double, Double)
computeTPRFPRWithPadding 0 _ _ _ = (0, 0)
computeTPRFPRWithPadding nthObs nObs actual probs = 
    if nthObs == nObs - 1 
    then (1, 1)
    else computeTPRFPR nthObs nObs actual probs

nthTrapezoid :: Int -> VU.Vector (Double, Double) -> Double
nthTrapezoid i vec = 
    let (tpr1, fpr1) = vec VU.! (i - 1)
        (tpr2, fpr2) = vec VU.! i
    in 0.5 * (tpr1 + tpr2) * (fpr2 - fpr1)

trapezoidRule :: VU.Vector (Double, Double) -> Double
trapezoidRule vec =
    let nObs = VU.length vec
        indices = [1..(nObs-1)]
    in Prelude.sum $ Prelude.map (\ i -> nthTrapezoid i vec) indices
    