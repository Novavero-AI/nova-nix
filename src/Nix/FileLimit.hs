{-# LANGUAGE CPP #-}

-- | The process's limit on the files it may have open at once.
--
-- A process starts with its parent's soft limit on open files, which on
-- macOS is 256 for the programs of a login session, far below the hard
-- limit.  nova-nix holds a descriptor for each file, directory and socket
-- it is reading or writing, so a deep tree, a large closure or many
-- downloads at once would fail with "Too many open files" under such a
-- limit, where upstream goes on: upstream raises its soft limit as it
-- starts, as far as the process may, and every process it starts, a
-- builder among them, inherits the raised limit.  'raiseFileLimit' does
-- the same.
module Nix.FileLimit
  ( raiseFileLimit,
  )
where

#if !defined(mingw32_HOST_OS)
import Control.Exception (IOException, try)
import Control.Monad (when)
import System.Posix.Resource (Resource (ResourceOpenFiles), ResourceLimit (..), ResourceLimits (..), getResourceLimit, setResourceLimit)
#endif
#if defined(darwin_HOST_OS)
import Foreign.C.Types (CInt (..))
#endif

-- | Raise the process's soft limit on open files to the most it may be:
-- its hard limit, or on macOS the kernel's limit on the files one process
-- may have open, where the kernel gives one.  A soft limit at that or
-- above it is left as it is.  A limit that cannot be read is left as it
-- is too, and so is one the system refuses to raise, as macOS does where
-- the hard limit is below the kernel's: the process runs under the limit
-- it has, only with fewer files open at once.  Every process started
-- after this inherits the raised limit, as a builder does upstream.
-- Windows has no such limit.
raiseFileLimit :: IO ()
#if defined(mingw32_HOST_OS)
raiseFileLimit = pure ()
#else
raiseFileLimit = try (getResourceLimit ResourceOpenFiles) >>= either ignored raise
  where
    ignored :: IOException -> IO ()
    ignored _ = pure ()
    raise limits = do
      target <- fileLimitTarget (hardLimit limits)
      when (softLimit limits `below` target) $
        try (setResourceLimit ResourceOpenFiles limits {softLimit = target}) >>= either ignored pure

-- | The soft limit 'raiseFileLimit' raises to, given the hard limit: the
-- hard limit itself, but on macOS the kernel's limit on the files one
-- process may have open, where the kernel gives one.  A macOS process's
-- hard limit is usually unlimited, and a program that sizes a table by
-- its soft limit (GNU patch before 2.8, which the bootstrap of nixpkgs on
-- macOS runs) runs out of memory under an unlimited one, while the
-- kernel's limit is the most descriptors the process can hold anyway.
fileLimitTarget :: ResourceLimit -> IO ResourceLimit
#if defined(darwin_HOST_OS)
fileLimitTarget hard = perProcess <$> c_nn_files_per_process
  where
    perProcess count
      | count >= 0 = ResourceLimit (toInteger count)
      | otherwise = hard

foreign import ccall unsafe "nn_cpus.h nn_files_per_process"
  c_nn_files_per_process :: IO CInt
#else
fileLimitTarget = pure
#endif

-- | Whether one limit is below another, an unlimited one being above
-- every number.  A limit the system reports as unknown, which neither
-- Linux nor macOS reports for open files, is below none and none is
-- below it, so it is neither raised nor raised to.
below :: ResourceLimit -> ResourceLimit -> Bool
below (ResourceLimit lower) (ResourceLimit higher) = lower < higher
below (ResourceLimit _) ResourceLimitInfinity = True
below _ _ = False
#endif
