-- | Entropy based on `/dev/urandom`.
module Entropy( getEntropy, entropySource ) where

import System.IO
import Foreign.Ptr     ( plusPtr )
import Raaz.Core



-- | The name of the source from which entropy is gathered. For
-- information purposes only.
entropySource :: String
entropySource = "/dev/urandom(generic posix)"

-- | Get random bytes from the system. Do not over use this function
-- as it is meant to be used by a PRG. This function reads bytes from
-- '/dev/urandom'.
--
-- Reads in a loop until the buffer is full or fails, so that a short
-- read does not leave part of the buffer uninitialised.
getEntropy ::  BYTES Int -> Ptr Word8 -> IO (BYTES Int)
getEntropy l@(BYTES n) ptr = withBinaryFile "/dev/urandom" ReadMode $ \ hand -> go hand 0
  where go hand done
          | done >= n = pure l
          | otherwise = do
              got <- hFillBuf hand (ptr `plusPtr` done) (BYTES (n - done))
              case got of
                BYTES g | g > 0     -> go hand (done + g)
                _                   -> fail "/dev/urandom: could not read enough bytes"
