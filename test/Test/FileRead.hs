-- | Tests of the words a file that cannot be opened or read is refused in
-- ("Nix.FileRead"), on each host, whatever host runs them.
module Test.FileRead
  ( testFileRead,
  )
where

import GHC.IO.Exception (IOErrorType (HardwareFault, InappropriateType, PermissionDenied), IOException (..))
import Nix.FileRead (openingFailure, readingFailure)
import Nix.Host (Host (..))
import Test.Harness (andThen, assertEqual, runTest, runTestM)

-- | Upstream names the file where its open fails, on either host; on a
-- Unix host it opens a directory and its read fails, naming no file, as
-- every read that fails does there; on Windows the open of a directory
-- fails, and a read that fails names the file.
testFileRead :: IO [Bool]
testFileRead = do
  putStrLn "file-read"
  sequence
    [ runTestM "a file that cannot be opened is refused naming it, with the reason, on either host" $ do
        refusals <- traverse (\host -> openingFailure host name notAsked denied) [PosixHost, WindowsHost]
        pure (assertEqual "refusals" (replicate 2 ("opening file \"" <> name <> "\": Permission denied")) refusals),
      runTestM "a directory is refused as upstream's read of it on a Unix host, and as an open on Windows, where nothing asks what the file is" $ do
        posix <- openingFailure PosixHost name (pure True) inappropriate
        posixFile <- openingFailure PosixHost name (pure False) inappropriate
        windows <- openingFailure WindowsHost name notAsked inappropriate
        pure $
          assertEqual "a Unix host's directory" "read of 65536 bytes: Is a directory" posix
            `andThen` assertEqual "a Unix host's other file" ("opening file \"" <> name <> "\": is a directory") posixFile
            `andThen` assertEqual "Windows" ("opening file \"" <> name <> "\": is a directory") windows,
      runTest "a read that fails is refused naming no file on a Unix host, and naming the file on Windows" $
        assertEqual "a Unix host" "read of 65536 bytes: Input/output error" (readingFailure PosixHost name hardwareFault)
          `andThen` assertEqual "Windows" ("reading 65536 bytes from \"" <> name <> "\": Input/output error") (readingFailure WindowsHost name hardwareFault)
    ]
  where
    name = "/cache/0123456789abcdfghijklmnpqrsvwxyz.narinfo"
    -- Whether the file is a directory, asked where it must not be.
    notAsked = ioError (userError "whether the file is a directory was asked")
    failure kind location description = IOError Nothing kind location description Nothing Nothing
    denied = failure PermissionDenied "openBinaryFile" "Permission denied"
    inappropriate = failure InappropriateType "openBinaryFile" "is a directory"
    hardwareFault = failure HardwareFault "hGetSome" "Input/output error"
