{-# LANGUAGE DeriveGeneric, DerivingVia, StandaloneDeriving #-}

-- | The aeson-compile-time test (CompileTime.hs) compiles this module
-- and checks how much GHC allocates while compiling it.
module Generic30 (T30 (..)) where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic, Generically (..))

data T30 = C1 | C2 | C3 | C4 | C5 | C6 | C7 | C8 | C9 | C10 | C11 | C12 | C13 | C14 | C15 | C16 | C17 | C18 | C19 | C20 | C21 | C22 | C23 | C24 | C25 | C26 | C27 | C28 | C29 | C30
  deriving (Eq, Show, Generic)

deriving via Generically T30 instance FromJSON T30
deriving via Generically T30 instance ToJSON T30
