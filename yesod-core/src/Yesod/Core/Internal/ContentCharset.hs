{-# LANGUAGE CPP #-}


-- | Decoders for charsets that rely on the @encoding@ package.
--
-- This module isolates the only @encoding@-related CPP in yesod-core. The
-- @encoding@ package does not build on Windows (it pulls in
-- @regex-compat@/@regex-posix@ and needs @system_encoding.h@), so the cabal
-- file gates it behind @WITH_DATA_ENCODING@. Callers stay CPP-free: they hand
-- a charset to 'extraCharsetDecoder' and use whatever decoder it returns.
module Yesod.Core.Internal.ContentCharset
  ( extraCharsetDecoder
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as LE (decodeUtf8With)
import qualified Data.Text.Encoding.Error as EE (lenientDecode)









-- | Decoder for charsets beyond the ones the caller handles directly (utf-8,
-- US-ASCII, latin1). It recognizes the CJK charsets that need the @encoding@
-- package; for any other charset — and for those charsets on Windows, where
-- @encoding@ is unavailable — it falls back to utf-8-lenient decoding.
extraCharsetDecoder :: B.ByteString -> L.ByteString -> TL.Text












extraCharsetDecoder _ = lenientUtf8


-- | The default decoder used when a charset is unrecognized or unsupported.
lenientUtf8 :: L.ByteString -> TL.Text
lenientUtf8 = LE.decodeUtf8With EE.lenientDecode
