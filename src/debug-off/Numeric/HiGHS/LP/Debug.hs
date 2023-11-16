module Numeric.HiGHS.LP.Debug where

import qualified Numeric.HiGHS.LP.FFI as FFI
import Foreign.C.String (withCString)
import Foreign.Ptr (Ptr)
import Control.Monad.HT (void)


initLog :: Ptr FFI.Highs -> IO ()
initLog model =
   void $
   withCString "output_flag" $
      \optName -> FFI.setBoolOptionValue model optName FFI.false
