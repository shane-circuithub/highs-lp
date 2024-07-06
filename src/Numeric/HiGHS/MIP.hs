{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{- |
Mixed integer programming
-}
module Numeric.HiGHS.MIP (
   solve,
   Highs.VarType,
   Highs.varTypeContinuous, Highs.varTypeInteger, Highs.varTypeSemiContinuous,
   Highs.varTypeSemiInteger, Highs.varTypeImplicitInteger,

   LP.Direction(..),
   Term(..), (LP..*),
   Constraints,
   LP.free, (LP.<=.), (LP.>=.), (LP.==.), (LP.>=<.),
   LPEnum.ModelStatus(..),
   Result,
   ) where

import qualified Numeric.HiGHS.LP.Enumeration as LPEnum
import qualified Numeric.HiGHS.LP.FFI as Highs
import qualified Numeric.HiGHS.LP.Debug as Debug
import qualified Numeric.HiGHS.LP.Private as Priv
import Numeric.HiGHS.LP.Private
         (Result, checkStatus, runContT, withBuffer,
          storeBounds, prepareRowBoundsArrays, prepareColumnBoundsArrays,
          storeConstraints, prepareConstraints,
          objectiveSense, examineStatus)

import qualified Numeric.LinearProgramming.Common as LP
import Numeric.LinearProgramming.Common
         (Bounds, Term(Term), Constraints, Direction(..), Objective)

import qualified Data.Array.Comfort.Storable as Array
import qualified Data.Array.Comfort.Shape as Shape
import Data.Array.Comfort.Storable (Array)

import Control.Monad.IO.Class (liftIO)
import Control.Exception (bracket)

import System.IO.Unsafe (unsafePerformIO)



solve ::
   (Shape.Indexed sh, Shape.Index sh ~ ix) =>
   Array sh Highs.VarType ->
   Bounds ix -> Constraints Double ix -> (Direction, Objective sh) ->
   Result sh
solve valType bounds constrs (dir,obj) =
   unsafePerformIO $
   let shape = Array.shape obj in
   let numCols = Shape.size shape in
   let numRows = length constrs in

   runContT $ do
   valTypePtr <- withBuffer valType
   objPtr <- withBuffer $ Array.map realToFrac obj
   (collbPtr,colubPtr) <-
      storeBounds $ prepareColumnBoundsArrays shape bounds
   (rowlbPtr,rowubPtr) <- storeBounds $ prepareRowBoundsArrays constrs

   let (coefficients, indices, rowStarts) = prepareConstraints shape constrs
   (coefficientsPtr, indexPtr, startPtr)
      <- storeConstraints (coefficients, indices, rowStarts)

   liftIO $ bracket Highs.create Highs.destroy $ \model -> do
      Debug.initLog model
      checkStatus $ Highs.passMip model
         (fromIntegral numCols)
         (fromIntegral numRows)
         (fromIntegral $ Shape.size $ Array.shape coefficients)
         Highs.matrixFormatRowwise
         (objectiveSense dir)
         0 objPtr
         collbPtr colubPtr
         rowlbPtr rowubPtr
         startPtr indexPtr coefficientsPtr
         valTypePtr

      examineStatus Priv.getResult shape model =<< Highs.run model
