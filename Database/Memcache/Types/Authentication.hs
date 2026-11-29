{-|
Module      : Database.Memcache.Types.Authentication
Description : Meta Text authentication types
Copyright   : (c) David Terei, 2016
License     : BSD
Maintainer  : code@davidterei.com
Stability   : stable
Portability : GHC
-}
module Database.Memcache.Types.Authentication (
        -- * Text authentication
        Authentication(..), Username, Password, validateCredentials,
    ) where

import           Data.ByteString          (ByteString)
import qualified Data.ByteString.Char8    as B8
-- | Username and password information for text auth-file authentication.
--
-- 'show' prints the password as @\<redacted\>@, so logging credentials, or a
-- server specification holding them, does not reveal it. The username is
-- shown.
data Authentication
    = Auth
        { -- | Username to send to the server.
          username :: !Username
          -- | Password to send to the server.
        , password :: !Password
        }
    -- | Do not authenticate the connection.
    | NoAuth
    deriving (Eq)

-- | The derived format, with the password replaced by @\<redacted\>@.
instance Show Authentication where
    showsPrec d (Auth user _) = showParen (d >= 11) $
        showString "Auth {username = " . shows user
            . showString ", password = <redacted>}"
    showsPrec _ NoAuth = showString "NoAuth"

-- | Username for text authentication.
type Username = ByteString

-- | Password for text authentication.
type Password = ByteString

-- | Check credentials before they are sent: neither part may contain a
-- space, CR, LF or NUL, and the username may not contain @:@. The
-- password may contain @:@, as memcached's auth file splits each line at
-- its first @:@. Either part may contain a tab: memcached splits the
-- credentials it is sent at spaces only, and its auth file ends a password
-- only at CR, LF or NUL.
validateCredentials :: Username -> Password -> Either String ()
validateCredentials user pass
    | B8.elem ':' user || B8.any forbidden user =
        Left "username contains a forbidden delimiter"
    | B8.any forbidden pass = Left "password contains a forbidden delimiter"
    | otherwise = Right ()
  where
    forbidden c = c == ' ' || c == '\r' || c == '\n' || c == '\0'
