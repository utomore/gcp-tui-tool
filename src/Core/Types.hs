-- | 全專案的核心型別（架構文件 §4.2）。
-- 這是最穩定的檔案：既有欄位語意不得修改，擴充只能新增欄位。
module Core.Types
  ( GcpContext (..)
  , Cell (..)
  , StatusKind (..)
  , Row (..)
  , Column (..)
  , ColWidth (..)
  , Action (..)
  , DetailSchema (..)
  , Drill (..)
  , ResourceView (..)
  , QueryView (..)
  , ServiceModule (..)
    -- * AI Assist 介接（架構文件 §7.3）
  , AssistSpec (..)
  , AssistTask (..)
  , AssistProvider (..)
  ) where

import Data.Aeson qualified as A
import Data.Text (Text)
import Data.Time (UTCTime)
import Network.HTTP.Client (Manager)

import Core.Error (GcpError)

-- | 執行環境：由 UI 層建構，傳給所有模組函式。
data GcpContext = GcpContext
  { gcProject :: Text
  , gcToken :: IO (Either GcpError Text) -- ^ 已含快取，直接呼叫即可
  , gcManager :: Manager
  , gcReadOnly :: Bool
  , gcAssist :: Maybe AssistProvider -- ^ Nothing = 未設定 GEMINI_API_KEY
  }

data StatusKind = StOk | StWarn | StErr | StPending
  deriving (Eq, Show)

data Cell
  = CellText Text
  | CellStatus StatusKind Text -- ^ UI 依 StatusKind 上色
  | CellTime UTCTime -- ^ UI 顯示為相對時間（"3m"）
  | CellSpark [Double] -- ^ UI 畫成 sparkline（時間序列）
  deriving (Eq, Show)

data Row = Row
  { rowKey :: Text -- ^ 資源唯一 ID（selfLink 或 name）
  , rowCells :: [Cell] -- ^ 長度必須等於 rvColumns
  , rowRaw :: A.Value -- ^ 原始 JSON；Detail 畫面與 Action 使用
  }
  deriving (Show)

data ColWidth = Fixed Int | Expand
  deriving (Eq, Show)

data Column = Column
  { colName :: Text
  , colWidth :: ColWidth
  }
  deriving (Eq, Show)

data Action = Action
  { actKey :: Char -- ^ 不得與全域鍵衝突（Core.Registry 驗證）
  , actName :: Text
  , actDanger :: Bool -- ^ True → UI 強制確認框；read-only 模式下隱藏
  , actRun :: GcpContext -> Row -> IO (Either GcpError Text) -- ^ Right = 成功訊息
  }

-- | Detail 畫面的呈現提示：哪些頂層欄位要置頂（依序）。
newtype DetailSchema = DetailSchema
  { dsPinned :: [Text]
  }
  deriving (Eq, Show)

-- | 向下鑽入：某資源列（父）→ 子資源表。例：dataset → tables。
-- drillInto 以 closure 帶入父列的識別資訊，回傳一個已 scoped 的子 ResourceView，
-- 其 rvId 須含父 scope（如 "bigquery.tables@analytics"）以區分快取。
data Drill = Drill
  { drillLabel :: Text -- ^ 子資源名稱（提示用，如 "tables"）
  , drillInto :: Row -> ResourceView -- ^ 依父列建構子 view
  }

-- | 一個「資源表」：模組的最小單位，對應 k9s 的一種資源畫面。
data ResourceView = ResourceView
  { rvId :: Text -- ^ 全域唯一，格式 "服務.資源"
  , rvTitle :: Text
  , rvAliases :: [Text] -- ^ command palette 別名
  , rvColumns :: [Column]
  , rvFetch :: GcpContext -> IO (Either GcpError [Row])
  , rvDescribe :: GcpContext -> Row -> IO (Either GcpError A.Value)
  , rvActions :: [Action]
  , rvPollSec :: Maybe Int -- ^ Nothing = 只手動刷新
  , rvDetailSchema :: Maybe DetailSchema -- ^ Detail 畫面置頂欄位
  , rvDrill :: Maybe Drill -- ^ Enter 可鑽入的子資源（Nothing = Enter 開 JSON）
  }

-- | 「查詢型」畫面：使用者輸入查詢字串 → 結果表。
-- Logs 搜尋、未來的 Monitoring 查詢都用這個抽象。
data QueryView = QueryView
  { qvId :: Text -- ^ 全域唯一（與 rvId 共用命名空間）
  , qvTitle :: Text
  , qvAliases :: [Text]
  , qvColumns :: [Column]
  , qvRun :: GcpContext -> Text -> IO (Either GcpError [Row])
  , qvAssist :: Maybe AssistSpec -- ^ 有值 → UI 提供 Ctrl-A 自然語言模式
  , qvPlaceholder :: Text -- ^ 輸入框提示文字
  }

data ServiceModule = ServiceModule
  { smId :: Text
  , smTitle :: Text
  , smViews :: [ResourceView]
  , smQueryViews :: [QueryView]
  , smApis :: [Text] -- ^ 需啟用的 GCP API
  }

-- | 模組宣告自己的查詢語言（純資料；模組不得直接呼叫 provider）。
data AssistSpec = AssistSpec
  { asDomain :: Text -- ^ 例："cloud-logging-filter"
  , asInstruction :: Text -- ^ 對 LLM 的 DSL 說明與限制
  }
  deriving (Eq, Show)

data AssistTask = AssistTask
  { atSpec :: AssistSpec
  , atInput :: Text -- ^ 使用者的自然語言
  , atContext :: [(Text, Text)] -- ^ 明確列出的上下文（project、資源名…）
  }
  deriving (Eq, Show)

-- | LLM 後端介面：任何 provider（Gemini、Claude…）都實作成這個型別。
newtype AssistProvider = AssistProvider
  { runAssist :: AssistTask -> IO (Either GcpError Text)
  }
