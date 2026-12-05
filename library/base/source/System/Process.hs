module System.Process where

import Data.List (intercalate)
import Hazy (primCallProcess)
import Data.Text (pack)
import System.IO.Internal (IO (..))

callProcess :: FilePath -> [String] -> IO ()
callProcess program arguments = do
  status <- IO (primCallProcess (pack program) (pack (intercalate "\n" arguments)))
  if status == 0
    then pure ()
    else error ("callProcess: " ++ program ++ " (exit " ++ show status ++ ")")
