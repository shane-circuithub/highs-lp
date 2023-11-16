{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
module Numeric.HiGHS.LP (
   simplex,
   LP.Direction(..),
   Term(..), (LP..*),
   Constraints,
   LP.free, (LP.<=.), (LP.>=.), (LP.==.), (LP.>=<.),
   Highs.ModelStatus,
   Result,
   ) where

-- ToDo: extend .* to functions of indices using a type class
import qualified Numeric.HiGHS.LP.FFI as Highs
import Numeric.HiGHS.LP.Private
         (Result, runContT, withBuffer,
          storeBounds, prepareRowBoundsArrays, prepareColumnBoundsArrays,
          objectiveSense, storeConstraints, examineStatus)

import qualified Numeric.LinearProgramming.Common as LP
import Numeric.LinearProgramming.Common
         (Bounds, Term(Term), Constraints, Direction(..), Objective)

import qualified Data.Array.Comfort.Storable as Array
import qualified Data.Array.Comfort.Shape as Shape

import qualified Control.Monad.Trans.Cont as MC
import Control.Monad.IO.Class (liftIO)

import System.IO.Unsafe (unsafePerformIO)

import qualified Foreign.Marshal.Alloc as Alloc
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (peek)


{- $setup
>>> import qualified Numeric.HiGHS.LP as LP
>>> import qualified Numeric.LinearProgramming.Test as TestLP
>>> import Numeric.HiGHS.LP ((.*), (==.), (<=.), (>=<.))
>>>
>>> import qualified Data.Array.Comfort.Storable as Array
>>> import qualified Data.Array.Comfort.Shape as Shape
>>>
>>> import qualified Test.QuickCheck as QC
>>> import Test.QuickCheck ((===), (.&&.), (.||.))
>>>
>>> type X = Shape.Element
>>> type PairShape = Shape.NestedTuple Shape.TupleIndex (X,X)
>>> type TripletShape = Shape.NestedTuple Shape.TupleIndex (X,X,X)
>>>
>>> pairShape :: PairShape
>>> pairShape = Shape.static
>>>
>>> tripletShape :: TripletShape
>>> tripletShape = Shape.static
>>>
>>> approxReal :: (Ord a, Num a) => a -> a -> a -> Bool
>>> approxReal tol x y = abs (x-y) <= tol
-}



{- |
>>> :{
   case Shape.indexTupleFromShape tripletShape of
      (x,y,z) ->
         fmap Array.toTuple $ snd $
         LP.simplex []
            [[2.*x, 1.*y] <=. 10, [1.*y, (5::Double).*z] <=. 20]
            (LP.Maximize, Array.fromTuple (4,-3,2) :: Array.Array TripletShape Double)
:}
Just (5.0,0.0,4.0)

>>> :{
   case Shape.indexTupleFromShape tripletShape of
      (x,y,z) ->
         fmap Array.toTuple $ snd $
         LP.simplex [y >=<. (-12,12)]
            [[1.*x, (-1).*y] <=. 10, [(-1).*y, (1::Double).*z] <=. 20]
            (LP.Maximize, Array.fromTuple (4,-3,2) :: Array.Array TripletShape Double)
:}
Just (22.0,12.0,32.0)

prop> :{
   \(QC.Positive posWeight) (QC.Positive negWeight) target ->
   case Shape.indexTupleFromShape pairShape of
      (pos,neg) ->
         let obj :: Array.Array PairShape Double
             obj = Array.fromTuple (posWeight,negWeight) in
         case snd $ LP.simplex []
                  [[1.*pos, (-1::Double).*neg] ==. target]
                  (LP.Minimize, obj) of
            Nothing -> QC.property False
            Just sol ->
               let absol = TestLP.scalarProduct obj sol in
               case Array.toTuple sol of
                  (posResult,negResult) ->
                     QC.property (absol>=0)
                     .&&.
                     (posResult === 0 .||. negResult === 0)
:}
prop> :{
   \target ->
   case Shape.indexTupleFromShape pairShape of
      (pos,neg) ->
         let obj :: Array.Array PairShape Double
             obj = Array.fromTuple (1,1) in
         case snd $ LP.simplex []
                  [[1.*pos, (-1::Double).*neg] ==. target]
                  (LP.Minimize, obj) of
            Nothing -> QC.property False
            Just sol ->
               let absol = TestLP.scalarProduct obj sol in
               case Array.toTuple sol of
                  (posResult,negResult) ->
                     QC.counterexample (show(absol,(posResult,negResult))) $
                     QC.property (approxReal 0.001 absol (abs target))
                     .&&.
                     (posResult === 0 .||. negResult === 0)
:}

prop> :{
   TestLP.forAllOrigin $ \origin ->
   TestLP.forAllProblem origin $ \bounds constrs ->
   QC.forAll (TestLP.genObjective origin) $ \(dir,obj) ->
   case snd $ LP.simplex bounds constrs (dir,obj) of
      Nothing -> False
      Just _ -> True
:}
prop> :{
   TestLP.forAllOrigin $ \origin ->
   TestLP.forAllProblem origin $ \bounds constrs ->
   QC.forAll (TestLP.genObjective origin) $ \(dir,obj) ->
   case snd $ LP.simplex bounds constrs (dir,obj) of
      Nothing -> QC.property False
      Just sol -> TestLP.checkFeasibility 0.1 bounds constrs sol
:}
prop> :{
   TestLP.forAllOrigin $ \origin ->
   TestLP.forAllProblem origin $ \bounds constrs ->
   QC.forAll (TestLP.genObjective origin) $ \(dir,obj) ->
   case snd $ LP.simplex bounds constrs (dir,obj) of
      Nothing -> QC.property False
      Just sol ->
         QC.forAll (QC.choose (0,1)) $ \lambda ->
         TestLP.checkFeasibility 0.1 bounds constrs $
         TestLP.affineCombination lambda sol (Array.map fromIntegral origin)
:}
prop> :{
   TestLP.forAllOrigin $ \origin ->
   TestLP.forAllProblem origin $ \bounds constrs ->
   QC.forAll (TestLP.genObjective origin) $ \(dir,obj) ->
   case snd $ LP.simplex bounds constrs (dir,obj) of
      Nothing -> QC.property False
      Just sol ->
         let opt = TestLP.scalarProduct obj sol in
         QC.forAll (QC.choose (0,1)) $ \lambda ->
            let val = TestLP.scalarProduct obj $
                        TestLP.affineCombination lambda sol (Array.map fromIntegral origin)
            in case dir of
                  LP.Minimize -> opt-0.01 <= val
                  LP.Maximize -> opt+0.01 >= val
:}
-}
simplex ::
   (Shape.Indexed sh, Shape.Index sh ~ ix) =>
   Bounds ix -> Constraints Double ix ->
   (Direction, Objective sh) -> Result sh
simplex bounds constrs (dir,obj) =
   unsafePerformIO $
   let shape = Array.shape obj in
   let numCols = Shape.size shape in
   let numRows = length constrs in
   runContT $ do
   colValuePtr <-       MC.ContT $ allocaArray numCols
   colDualPtr <-        MC.ContT $ allocaArray numCols
   rowValuePtr <-       MC.ContT $ allocaArray numRows
   rowDualPtr <-        MC.ContT $ allocaArray numRows
   colBasisStatusPtr <- MC.ContT $ allocaArray numCols
   rowBasisStatusPtr <- MC.ContT $ allocaArray numRows
   modelStatusPtr <-    MC.ContT Alloc.alloca

   objPtr <- withBuffer $ Array.map realToFrac obj
   (collbPtr,colubPtr) <-
      storeBounds $ prepareColumnBoundsArrays shape bounds
   (rowlbPtr,rowubPtr) <- storeBounds $ prepareRowBoundsArrays constrs

   (coefficientsShape, coefficientsPtr, indexPtr, startPtr)
      <- storeConstraints shape constrs

   liftIO $ do
      status <-
         Highs.lpCall
            (fromIntegral numCols)
            (fromIntegral numRows)
            (fromIntegral $ Shape.size coefficientsShape)
            Highs.matrixFormatRowwise
            (objectiveSense dir)
            0 objPtr
            collbPtr colubPtr
            rowlbPtr rowubPtr
            startPtr indexPtr coefficientsPtr
            colValuePtr colDualPtr rowValuePtr rowDualPtr
            colBasisStatusPtr rowBasisStatusPtr
            modelStatusPtr

      examineStatus shape colValuePtr status =<< peek modelStatusPtr
