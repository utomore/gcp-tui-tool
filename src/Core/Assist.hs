-- | AI Assist 介接層（架構文件 §7.3）：自然語言 → 查詢 DSL。
-- 通用能力：任何模組宣告 AssistSpec 即可由 UI 觸發；provider 可抽換。
module Core.Assist
  ( geminiProvider
  , assistFromEnv
  ) where

import Control.Exception (try)
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Client
import Network.HTTP.Types.Status (statusCode)
import System.Environment (lookupEnv)

import Core.Error (GcpError (..))
import Core.Json (jIx, jText, jVal)
import Core.Types (AssistProvider (..), AssistTask (..), AssistSpec (..))

-- | 從環境變數建 provider：GEMINI_API_KEY 未設定則回 Nothing（功能靜默停用）。
assistFromEnv :: Manager -> IO (Maybe AssistProvider)
assistFromEnv mgr = do
  mkey <- lookupEnv "GEMINI_API_KEY"
  mmodel <- lookupEnv "GCP_TOOL_ASSIST_MODEL"
  pure $ case mkey of
    Just key
      | not (null key) ->
          Just (geminiProvider mgr (T.pack key) (T.pack (fromMaybe "gemini-2.5-flash" mmodel)))
    _ -> Nothing

-- | Gemini generateContent REST provider。
geminiProvider :: Manager -> Text -> Text -> AssistProvider
geminiProvider mgr apiKey model = AssistProvider $ \task -> do
  let url =
        "https://generativelanguage.googleapis.com/v1beta/models/"
          <> model
          <> ":generateContent"
      sys = systemPrompt task
      body =
        object
          [ "system_instruction" .= object ["parts" .= [object ["text" .= sys]]]
          , "contents"
              .= [ object
                    [ "role" .= ("user" :: Text)
                    , "parts" .= [object ["text" .= atInput task]]
                    ]
                 ]
          ]
  case parseRequest (T.unpack url) of
    Nothing -> pure (Left (HttpError 0 ("無效的 URL：" <> url)))
    Just req0 -> do
      let req =
            req0
              { method = "POST"
              , requestHeaders =
                  [ ("Content-Type", "application/json")
                  , ("x-goog-api-key", TE.encodeUtf8 apiKey)
                  ]
              , requestBody = RequestBodyLBS (encode body)
              , responseTimeout = responseTimeoutMicro 60_000_000
              }
      r <- try (httpLbs req mgr)
      pure $ case r of
        Left (e :: HttpException) -> Left (HttpError 0 (T.pack (show e)))
        Right resp ->
          let sc = statusCode (responseStatus resp)
              rbody = responseBody resp
           in if sc >= 200 && sc < 300
                then extractText rbody
                else Left (HttpError sc (T.take 300 (TE.decodeUtf8Lenient (BL.toStrict rbody))))

systemPrompt :: AssistTask -> Text
systemPrompt task =
  T.unlines $
    [ asInstruction (atSpec task)
    , ""
    , "規則：只輸出最終的查詢語法本身，不要解釋、不要 markdown code fence。"
    ]
      <> case atContext task of
        [] -> []
        ctx -> "" : "已知上下文：" : [k <> ": " <> v | (k, v) <- ctx]

extractText :: BL.ByteString -> Either GcpError Text
extractText body = case eitherDecode body of
  Left e -> Left (ParseError (T.pack e))
  Right (v :: Value) ->
    case jVal ["candidates"] v >>= jIx 0 >>= jVal ["content", "parts"] >>= jIx 0 >>= jText ["text"] of
      Just t -> Right (stripFences (T.strip t))
      Nothing -> Left (ParseError "Gemini 回應中沒有文字內容")

-- | 保險：模型仍回 ```…``` 時拆掉 fence。
stripFences :: Text -> Text
stripFences t =
  case filter (not . ("```" `T.isPrefixOf`)) (T.lines t) of
    [] -> t
    ls -> T.strip (T.unlines ls)
