module App.Error (runSafely) where

import Control.Exception (Handler (..), IOException, catches)
import Database.MySQL.Base (ERRException (..), ERR (errCode))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (ioeGetErrorString, isUserError)

-- Never dump connection settings or raw SQL parameter values to the console.
runSafely :: IO () -> IO Bool
runSafely action = (action >> pure True) `catches` [Handler sqlError, Handler ioErrorHandler]
  where
    failure message = hPutStrLn stderr ("Error: " ++ message) >> pure False
    ioErrorHandler :: IOException -> IO Bool
    ioErrorHandler err = failure $
      if isUserError err then ioeGetErrorString err
      else "I/O failed. Check the server, connection settings and local files."
    sqlError :: ERRException -> IO Bool
    sqlError (ERRException err) = failure $ case errCode err of
      1062 -> "A record with this unique value already exists (for example, email)."
      1452 -> "A referenced record does not exist. Check the publication, author or reader IDs."
      1451 -> "This record is still referenced by other records."
      1146 -> "Database tables are missing. Run with --init first."
      1045 -> "Database access denied. Check credentials and permissions."
      1049 -> "The configured database does not exist."
      1406 -> "A field exceeds the database length limit."
      code -> "Database operation failed (MySQL code " ++ show code ++ ")."
