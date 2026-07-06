-- | REST 呼叫層：認證標頭、錯誤轉型、429/5xx 指數退避重試、分頁。
-- 模組不得自行重試（架構文件 §5.1）。
module Core.Http
  ( getJSON
  , postJSON
  , getPaginated
  ) where

import Control.Exception (try)
import Data.Word (Word32)
import Data.Aeson (Value (..), eitherDecode, encode)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Client
import Network.HTTP.Types.Status (statusCode)

import Core.Error (GcpError (..))
import Core.Json (jText)
import Core.Types (GcpContext (..))

getJSON :: GcpContext -> Text -> IO (Either GcpError Value)
getJSON ctx url = withRetry (attempt ctx "GET" url Nothing)

postJSON :: GcpContext -> Text -> Value -> IO (Either GcpError Value)
postJSON ctx url body = withRetry (attempt ctx "POST" url (Just body))

-- | 追蹤 nextPageToken 取回所有分頁（每頁的原始 JSON）。
getPaginated :: GcpContext -> Text -> IO (Either GcpError [Value])
getPaginated ctx baseUrl = go baseUrl []
  where
    go url acc = do
      r <- getJSON ctx url
      case r of
        Left e -> pure (Left e)
        Right v -> case jText ["nextPageToken"] v of
          Just tok
            | not (T.null tok) ->
                go (addParam baseUrl "pageToken" tok) (v : acc)
          _ -> pure (Right (reverse (v : acc)))
    addParam base k val =
      base <> (if "?" `T.isInfixOf` base then "&" else "?") <> k <> "=" <> val

attempt :: GcpContext -> BC.ByteString -> Text -> Maybe Value -> IO (Either GcpError Value)
attempt ctx verb url mbody = do
  etok <- gcToken ctx
  case etok of
    Left e -> pure (Left e)
    Right tok -> case parseRequest (T.unpack url) of
      Nothing -> pure (Left (HttpError 0 ("無效的 URL：" <> url)))
      Just req0 -> do
        let req =
              req0
                { method = verb
                , requestHeaders =
                    [ ("Authorization", "Bearer " <> TE.encodeUtf8 tok)
                    , ("Content-Type", "application/json")
                    ]
                , requestBody = maybe (RequestBodyLBS "") (RequestBodyLBS . encode) mbody
                , -- 15s：偏短讓退避重試快速輪替；UI 層另有 watchdog 兜底
                  responseTimeout = responseTimeoutMicro 15_000_000
                }
        r <- try (httpLbs req (gcManager ctx))
        pure $ case r of
          Left (e :: HttpException) -> Left (HttpError 0 (T.pack (show e)))
          Right resp ->
            let sc = statusCode (responseStatus resp)
                body = responseBody resp
             in if sc >= 200 && sc < 300
                  then
                    if BL.null body
                      then Right Null
                      else either (Left . ParseError . T.pack) Right (eitherDecode body)
                  else Left (mapHttpError sc body)

mapHttpError :: Int -> BL.ByteString -> GcpError
mapHttpError sc body =
  let msg =
        fromMaybe
          (T.take 300 (TE.decodeUtf8Lenient (BL.toStrict body)))
          (either (const Nothing) (jText ["error", "message"]) (eitherDecode body))
   in case sc of
        401 -> AuthError msg
        403
          | "has not been used" `T.isInfixOf` msg || "is disabled" `T.isInfixOf` msg ->
              ApiDisabled msg
          | otherwise -> PermissionDenied msg
        404 -> NotFound msg
        429 -> RateLimited
        _ -> HttpError sc msg

-- | C 層 sleep：不經 GHC timer manager（該 manager 在 macOS + vty 下
-- 偶發凍結，threadDelay 會永不醒來；見 UI.App 的說明）。
foreign import ccall safe "unistd.h sleep" c_sleep :: Word32 -> IO Word32

-- | 429 / 5xx / 連線層錯誤：1s、1s、2s 退避重試。
withRetry :: IO (Either GcpError a) -> IO (Either GcpError a)
withRetry act = go [1, 1, 2]
  where
    go delays = do
      r <- act
      case r of
        Left e
          | retryable e
          , (d : rest) <- delays -> do
              _ <- c_sleep d
              go rest
        _ -> pure r
    retryable RateLimited = True
    retryable (HttpError c _) = c == 0 || c >= 500
    retryable _ = False
