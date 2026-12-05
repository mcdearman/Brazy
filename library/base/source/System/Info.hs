module System.Info where

import Hazy (primOS)
import Data.Text (unpack)

os :: String
os = unpack primOS
