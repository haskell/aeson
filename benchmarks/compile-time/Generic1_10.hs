{-# LANGUAGE DeriveGeneric, DerivingVia, StandaloneDeriving #-}

-- | The aeson-compile-time test (CompileTime.hs) compiles this module
-- and checks how much GHC allocates while compiling it.
--
-- This covers the 'Generically1' instances, whose list methods
-- ('liftToJSONList', 'liftParseJSONList', ...) are defined with
-- 'Data.Aeson.Types.defaultLiftToJSONList' and friends. Those must inline
-- even when unapplied, or GHC specializes them and duplicates the generic
-- code, about doubling the allocations.
module Generic1_10 (T10 (..)) where

import Data.Aeson (FromJSON1, ToJSON1)
import GHC.Generics (Generic1, Generically1 (..))

data T10 a = C1 a | C2 a | C3 a | C4 a | C5 a | C6 a | C7 a | C8 a | C9 a | C10 a
  deriving (Generic1)

deriving via Generically1 T10 instance FromJSON1 T10
deriving via Generically1 T10 instance ToJSON1 T10
