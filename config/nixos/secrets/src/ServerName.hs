-- | What a TLS client asks for, before anything is answered.
module ServerName (peekServerName) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (listToMaybe)
import Network.Socket.BufferPool (makeRecvN)
import Network.TLS.Internal

-- | The name of the server, if TLS begins here and has one, and all that was received to find it.
peekServerName :: IO ByteString -> IO (Maybe String, ByteString)
peekServerName receive = do
    seen <- newIORef ""
    exactly <- makeRecvN "" do
        chunk <- receive
        modifyIORef' seen (<> chunk)
        pure chunk
    let hello message = do
            header <- exactly 5
            case decodeHeader header of
                Right (Header ProtocolType_Handshake _ size) -> do
                    fragment <- exactly (fromIntegral size)
                    let longer = message <> fragment
                    case decodeHandshakeRecord longer of
                        GotSuccess found -> pure (nameIn found)
                        GotSuccessRemaining found _ -> pure (nameIn found)
                        GotPartial _ | ByteString.length fragment == fromIntegral size && size > 0 -> hello longer
                        _ -> pure Nothing
                _ -> pure Nothing
    name <- hello ""
    (name,) <$> readIORef seen
  where
    nameIn (kind, content) = case decodeHandshake (CurrentParams TLS12 Nothing) kind content of
        Right (ClientHello CH{chExtensions}) ->
            listToMaybe
                [ name
                | ExtensionRaw EID_ServerName bytes <- chExtensions
                , Just (ServerName names) <- [extensionDecode MsgTClientHello bytes]
                , ServerNameHostName name <- names
                ]
        _ -> Nothing
