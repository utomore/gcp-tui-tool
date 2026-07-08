# gcp-tool 系統架構設計報告

k9s 風格的 GCP 資源管理 TUI。本文件是實作的唯一權威規格（single source of truth），
未來交給任何 AI 或人類實作時，皆以本文件的規範為準。

- 語言 / 工具鏈：**Haskell, GHC 9.14.1（硬限制）, cabal-install 3.16+, GHC2024**
- TUI 框架：**brick 2.12+ / vty 6.6+**（已於 2026-07-06 驗證可在 GHC 9.14.1 解出建置計畫）
- 執行環境假設：使用者機器已安裝並登入 gcloud CLI（SDK 575+）

---

## 1. 目標與範圍

### 1.1 功能需求
- 以 k9s 的互動模式瀏覽 GCP 資源：資源列表 → 詳細內容 → 操作。
- **模組化服務**：每個 GCP 服務是一個獨立模組（Compute Engine、BigQuery、Cloud Run⋯），
  新增模組即自動出現在 UI 中，不需改動核心程式。
- 支援**滑鼠點擊**（點選列、點擊分頁/按鈕）與完整鍵盤操作。
- **搜尋 Cloud Logging 日誌**與**查詢 Cloud Monitoring 指標**（可行性見 §7，結論：做得到）。
- 資源操作（啟動/停止 VM、取消 BigQuery job 等），破壞性操作需確認。

### 1.2 非功能需求
- 不要求即時性：以「手動刷新 + 每個 view 自訂的輪詢間隔（預設 30–60 秒）」為模型。
- UI 執行緒**永遠不被網路 IO 阻塞**（見 §5 並行模型，這是硬規範）。
- 單一靜態執行檔發佈（`cabal install`），不依賴 runtime plugin 載入。
- 安全：預設提供 `--read-only` 模式；所有破壞性操作走確認對話框。

### 1.3 明確不做（v1）
- 不做即時串流（log tail 用輪詢模擬，見 §7）。
- 不做 runtime 動態載入模組（Haskell 動態載入成本過高，採**編譯期註冊**，見 §4.4）。
- 不做 gRPC（全部走 REST JSON）。

---

## 2. 關鍵決策：REST API vs 封裝 gcloud

**結論：以 GCP REST API 為主要資料來源；gcloud 只負責兩件事——取得 access token、
以及少數沒有合理 REST 介面的特例操作（如 SSH）。**

| 面向 | REST API | 封裝 gcloud |
|---|---|---|
| 延遲 | 一次 HTTP 往返（~100–300ms） | 每次呼叫啟動 Python，實測 1–3 秒 |
| 並行 | 可同時發多個請求（async） | 多個子行程，成本高且 gcloud 有全域設定鎖風險 |
| 分頁 / server-side filter / partial response | 原生支援（`pageToken`、`filter`、`fields`） | 部分支援，粒度受 CLI 限制 |
| 輸出穩定性 | API 有版本保證（v1 穩定） | `--format=json` 大致穩定，但欄位本質上就是 REST 資源 |
| 實作成本 | 需自寫 aeson 解析 | 同樣需解析 JSON，**解析成本幾乎相同** |
| 認證 | 需自行拿 token | 內建 |

決策理由：兩條路都要解析同一份 JSON（gcloud 的 JSON 輸出就是 REST 資源的映射），
所以 gcloud 唯一省下的是認證，卻換來每次操作 1–3 秒的延遲——在 TUI 裡按一下刷新等三秒
是不可接受的體驗。而認證問題用「向 gcloud 借 token」即可用十行程式解決。

**不使用 `gogol`**（Haskell 的 GCP SDK）：套件龐大、維護節奏慢，對 GHC 9.14.1 的相容性
是風險；我們只需要每個服務的 2–4 個 endpoint，手寫 `http-client` + `aeson` 更可控。

架構上仍保留逃生門：資料來源被抽象成 `Core.Http`（REST）與 `Core.Gcloud`（子行程）
兩個能力，模組作者原則上只准用 REST，需要用 gcloud 時必須在 PR/報告中說明理由。

---

## 3. 整體架構

```
┌─────────────────────────────────────────────────────────┐
│                     brick UI 執行緒                       │
│  App state (AppState) / 渲染 / 鍵盤+滑鼠事件處理             │
│        ▲ BChan GcpEvent（背景結果送回 UI）                  │
│        │                          │ 提交 FetchRequest      │
│        │                          ▼                       │
│  ┌─────┴──────────────────────────────────┐               │
│  │            Worker 層（async）            │               │
│  │  每個請求一個 async；結果寫回 BChan        │               │
│  └─────┬──────────────────────────────────┘               │
│        │ 呼叫                                              │
│  ┌─────▼──────────────────────────────────┐               │
│  │              Core 層                    │               │
│  │  Auth（token 快取）· Http（REST + 重試）   │               │
│  │  Gcloud（子行程，特例用）· Cache · Config   │               │
│  └─────┬──────────────────────────────────┘               │
│        │ 被引用（依賴方向：Services → Core，禁止反向）         │
│  ┌─────▼──────────────────────────────────┐               │
│  │        Services 模組（編譯期註冊）          │               │
│  │  Compute · BigQuery · CloudRun          │               │
│  │  Logging · Monitoring · …               │               │
│  └────────────────────────────────────────┘               │
└─────────────────────────────────────────────────────────┘
```

### 3.1 目錄結構（規範，AI 實作時不得任意更動）

```
gcp-tool.cabal
app/Main.hs                  -- 只做參數解析與啟動，10 行內
src/
  Core/
    Types.hs                 -- §4 的所有核心型別；全專案最穩定的檔案
    Registry.hs              -- allModules :: [ServiceModule]（唯一註冊點）
    Auth.hs                  -- token 取得與快取
    Http.hs                  -- REST 呼叫、分頁、重試、錯誤轉型
    Gcloud.hs                -- gcloud 子行程封裝（特例用）
    Config.hs                -- ~/.config/gcp-tool/config.yaml
    Error.hs                 -- GcpError
  UI/
    App.hs                   -- brick App 定義、事件迴圈
    State.hs                 -- AppState、導航堆疊
    Events.hs                -- 鍵盤/滑鼠/自訂事件分派
    Views/                   -- Table, Detail, Palette, LogSearch, Confirm, StatusBar
    Theme.hs
  Services/
    Compute.hs               -- 一個服務 = 一個檔案（超過 400 行才拆子目錄）
    BigQuery.hs
    CloudRun.hs
    Logging.hs
    Monitoring.hs
test/
  Fixtures/                  -- 真實 API 回應的 JSON 快照（去識別化）
  Services/ComputeSpec.hs    -- 每個模組的 golden/parsing 測試
```

**依賴方向鐵律**：
- `Services/*` 只能 import `Core.*`，**禁止** import `UI.*`。
- `UI/*` **禁止** import `Services.*`；UI 只透過 `Core.Registry.allModules` 取得模組。
- `Core/*` 不 import `UI` 也不 import `Services`（`Registry.hs` 是唯一例外，它 import 所有 Services）。

---

## 4. 核心抽象：ServiceModule

### 4.1 設計選擇：record-of-functions，而非 typeclass

模組介面用**函式紀錄（record of functions）**表達，不用 typeclass + existential wrapper。
理由：異質列表 `[ServiceModule]` 直接成立、不需 GADT/existential 樣板、對後續 AI 實作者
的認知負擔最低、且模組可以在 runtime 依 config 過濾。這是刻意的簡化，不得改回 typeclass。

### 4.2 核心型別（`Core/Types.hs`，節錄；實作時以此為骨架）

```haskell
-- | 執行環境：由 UI 層建構，傳給所有模組函式。
data GcpContext = GcpContext
  { gcProject :: Text
  , gcRegion  :: Maybe Text
  , gcToken   :: IO Token          -- 已含快取，模組直接呼叫即可
  , gcHttp    :: HttpRunner        -- 見 Core.Http；封裝重試/分頁/錯誤
  , gcReadOnly :: Bool
  }

data Cell
  = CellText Text
  | CellStatus StatusKind Text     -- Ok | Warn | Err | Pending，UI 負責上色
  | CellTime UTCTime               -- UI 負責顯示為相對時間 "3m ago"
  | CellNum  Scientific

data Row = Row
  { rowKey   :: Text               -- 資源唯一 ID（selfLink 或 name）
  , rowCells :: [Cell]             -- 長度必須等於 rvColumns
  , rowRaw   :: Aeson.Value        -- 原始 JSON，Detail 畫面與 Action 使用
  }

data Column = Column { colName :: Text, colWidth :: ColWidth }

data Action = Action
  { actKey    :: Char              -- 快捷鍵，不得與全域鍵（§6.2）衝突
  , actName   :: Text              -- 顯示於底部提示列
  , actDanger :: Bool              -- True → UI 強制彈出確認框；read-only 模式下隱藏
  , actRun    :: GcpContext -> Row -> IO (Either GcpError Text)  -- Right = 成功訊息
  }

-- | 一個「資源表」：模組的最小單位，對應 k9s 的一種資源畫面。
data ResourceView = ResourceView
  { rvId      :: Text              -- 全域唯一，格式 "服務.資源"，如 "compute.instances"
  , rvTitle   :: Text
  , rvAliases :: [Text]            -- command palette 別名，如 ["vm", "instances"]
  , rvColumns :: [Column]
  , rvFetch   :: GcpContext -> IO (Either GcpError [Row])
  , rvDescribe:: GcpContext -> Row -> IO (Either GcpError Aeson.Value) -- Nothing 時用 rowRaw
  , rvActions :: [Action]
  , rvPollSec :: Maybe Int         -- Nothing = 只手動刷新
  }

-- | 「查詢型」畫面：使用者輸入查詢字串 → 結果表。
-- Logs 搜尋、未來的 Monitoring 查詢、BigQuery SQL 都用這個抽象。
data QueryView = QueryView
  { qvId          :: Text            -- "logging.search"
  , qvTitle       :: Text
  , qvAliases     :: [Text]
  , qvColumns     :: [Column]
  , qvRun         :: GcpContext -> Text -> IO (Either GcpError [Row])
  , qvAssist      :: Maybe AssistSpec -- 有值 → UI 提供 Ctrl-A 自然語言模式
  , qvPlaceholder :: Text            -- 輸入框提示文字
  }

data ServiceModule = ServiceModule
  { smId         :: Text             -- "compute"
  , smTitle      :: Text             -- "Compute Engine"
  , smViews      :: [ResourceView]
  , smQueryViews :: [QueryView]
  , smApis       :: [Text]           -- 需啟用的 API，如 "compute.googleapis.com"
  }                                  -- （403 時 UI 據此給出可讀的提示）
```

### 4.3 模組實作範例（`Services/Compute.hs` 的形狀）

```haskell
module Services.Compute (computeModule) where

import Core.Types
import Core.Http (getPaginatedJSON)

computeModule :: ServiceModule
computeModule = ServiceModule
  { smId = "compute", smTitle = "Compute Engine"
  , smApis = ["compute.googleapis.com"]
  , smViews = [instancesView]
  }

instancesView :: ResourceView
instancesView = ResourceView
  { rvId = "compute.instances", rvTitle = "VM Instances"
  , rvAliases = ["vm", "instances", "ce"]
  , rvColumns = [Column "NAME" Expand, Column "ZONE" (Fixed 20), …]
  , rvFetch = \ctx ->
      -- aggregatedList 一次跨所有 zone，不要逐 zone 打
      fmap (fmap parseInstances) $
        getPaginatedJSON ctx
          ("https://compute.googleapis.com/compute/v1/projects/"
             <> gcProject ctx <> "/aggregated/instances")
  , rvActions =
      [ Action 's' "start" False startInstance
      , Action 'S' "stop"  True  stopInstance    -- danger → 確認框
      , Action 'D' "delete" True deleteInstance
      ]
  , rvPollSec = Just 45
  , … }
```

### 4.4 註冊機制（編譯期）

`Core/Registry.hs` 是唯一註冊點：

```haskell
allModules :: [ServiceModule]
allModules =
  [ Compute.computeModule
  , BigQuery.bigqueryModule
  , CloudRun.cloudRunModule
  , Logging.loggingModule
  , Monitoring.monitoringModule
  ]
```

「新增模組就能在 UI 看到」由此達成：UI 啟動時展開 `allModules` 建立
view 索引與 palette 別名表。config 可停用模組（`disabled_modules: [bigquery]`）。
Registry 啟動時驗證 `rvId` 與 aliases 全域唯一，重複即 `error`（fail-fast）。

---

## 5. 並行與狀態模型（硬規範）

brick 是單執行緒事件迴圈，因此：

1. **`EventM` 內禁止任何網路 IO / 子行程呼叫。** 這是最重要的一條規範。
2. 所有抓取動作走：UI 發出需求 → `async` worker 執行 `rvFetch` →
   結果以 `BChan GcpEvent` 寫回 → UI 收到 `AppEvent` 更新畫面。

```haskell
data GcpEvent
  = FetchDone   Text (Either GcpError [Row])   -- viewId + 結果
  | ActionDone  Text (Either GcpError Text)
  | TokenExpired
  | Tick                                        -- 秒級時鐘，驅動輪詢與相對時間
```

3. 每個 view 的資料存在 `AppState` 內的 `Map Text ViewData`，
   `ViewData = { rows, fetchedAt, status = Loading | Ready | Failed GcpError }`。
   舊資料在重新抓取時**保留顯示**（stale-while-revalidate），只在狀態列顯示 spinner。
4. 同一 view 同時只允許一個進行中的 fetch（以 `Map Text (Async ())` 去重；
   切換畫面時 `cancel` 不再需要的 fetch）。
5. 輪詢：全域 `Tick` 事件檢查各 view 的 `rvPollSec` 與 `fetchedAt` 決定是否重抓，
   只輪詢**目前可見**的 view。

### 5.1 錯誤處理

- `Core.Http` 把 HTTP 錯誤轉成結構化 `GcpError`：
  `AuthError | ApiDisabled Text | PermissionDenied | RateLimited | NotFound | HttpError Int Text | ParseError Text`。
- 429 / 5xx：指數退避重試（0.5s、1s、2s，最多 3 次），在 `Core.Http` 統一做，模組不自己重試。
- 403 且訊息含 API not enabled → `ApiDisabled`，UI 顯示
  「請執行 gcloud services enable compute.googleapis.com」。
- 模組函式一律回 `Either GcpError`，**禁止讓例外逃到 UI 執行緒**（worker 外層仍有
  `try` 兜底，未預期例外轉成 `HttpError`）。

---

## 6. UI 設計

### 6.1 畫面與導航（k9s 對齊）

- **導航堆疊**：`Table → Detail → Logs`，`Esc` 返回上一層。
- **Command palette（`:`）**：輸入 view 別名跳轉（`:vm`、`:bq.jobs`、`:run`），
  模糊比對 `rvAliases`。`:project <id>` 切換專案（清空所有 cache 重抓）。
- **過濾（`/`）**：對目前表格做 client-side 子字串/fuzzy 過濾。
- **Detail 畫面**：以語法上色的 JSON/YAML 呈現 `rowRaw` 或 `rvDescribe` 結果。
- **狀態列**：目前 project、view、資料時間（"fetched 32s ago"）、錯誤提示。

### 6.2 全域鍵（模組 Action 不得占用）

`: / Esc Enter q r（刷新） ? （說明） Tab` 以及方向鍵/`j k`。

### 6.3 滑鼠支援（可行，brick 原生）

- 啟動時開啟 vty mouse mode：`setMode (outputIface vty) Mouse True`。
- 可點擊元件以 `clickable <WidgetName>` 標記；`EventM` 會收到
  `MouseDown name button mods location`。
- v1 支援範圍：點選表格列（選取）、雙擊 = Enter、點擊狀態列的 project 名開啟切換、
  滾輪捲動表格。
- 已知限制：需 terminal 支援 mouse reporting（iTerm2 / kitty / WezTerm / Ghostty 皆可）；
  開啟 mouse mode 後，terminal 原生選取文字需按住 Option/Shift——在 README 註明即可。

---

## 7. Logs 與 Metrics 搜尋：可行性答案

**兩者都做得到，且不需要 gRPC。**

### 7.1 Cloud Logging（v1 就做）
- Endpoint：`POST https://logging.googleapis.com/v2/entries:list`，
  body 帶 `resourceNames=["projects/<p>"]`、`filter`（完整 Logging filter 語法）、
  `orderBy="timestamp desc"`、`pageSize`。
- UI：Logging 模組宣告一個 QueryView（`:logs`），上方 filter 輸入框、下方結果列表；
  另外每個資源的 Action 可帶入預組 filter（例如在 VM 上按 `l` →
  `resource.type="gce_instance" AND resource.labels.instance_id="…"`）。
- 「準即時 tail」：真正的 `entries:tail` 是 gRPC-only，**不做**；
  以每 3–5 秒帶 timestamp cursor 的輪詢模擬，符合「不需要非常即時」。

### 7.2 Cloud Monitoring（✅ 已實作，M7）
- Endpoint：`timeSeries:list`（GET，monitoring filter）。固定查詢過去 1 小時、
  `aggregation.alignmentPeriod=60s` + `perSeriesAligner=ALIGN_MEAN`，每條序列一列。
- 呈現「數值（LAST/MIN/MAX）+ sparkline」：sparkline 用 Unicode block（`▁▂▃▄▅▆▇█`），
  純函式 `Core.Fmt.sparkline`，值為新的 `Cell` 變體 `CellSpark [Double]`
  （模組只產生 `[Double]`，UI 負責畫成字元——維持「資料 vs 呈現」分離）。
- 點數以 `Core.Fmt.downsample` 等距下採樣到 24 點以符合欄寬。
- 查詢字串經 `renderSimpleQuery` 正確 URL-encode。空 filter 時回傳可讀提示。
- 未做（可再擴充）：`timeSeries:query`（PromQL）、DELTA/RATE 對齊選擇、完整圖表、分頁
  （目前 `pageSize=50` 單頁）。

### 7.3 AI Assist 介接層（`Core/Assist.hs`）——自然語言 → 查詢語法

需求：使用者用自然語言描述（「找出過去一小時 web-1 的 5xx 錯誤」），由 LLM 產生
Logging filter / Monitoring 查詢等 DSL。**這是一個通用介接能力，放在 Core，
禁止寫死在任何服務模組內**——未來 BigQuery SQL、gcloud filter 等都會複用。

抽象設計（已實作於 `Core/Types.hs` + `Core/Assist.hs`）：

```haskell
-- 模組「宣告」自己的查詢語言是什麼（宣告式，不含任何 LLM 邏輯）
data AssistSpec = AssistSpec
  { asDomain      :: Text   -- 例："cloud-logging-filter"
  , asInstruction :: Text   -- 對 LLM 的說明：目標 DSL 的語法規則、範例、限制
  }

data AssistTask = AssistTask
  { atSpec    :: AssistSpec
  , atInput   :: Text             -- 使用者的自然語言
  , atContext :: [(Text, Text)]   -- 執行期上下文（目前 project、選取的資源…）
  }

-- Provider 介面：任何 LLM 後端都實作成這個型別
newtype AssistProvider = AssistProvider
  { runAssist :: AssistTask -> IO (Either GcpError Text) }
```

分工規範（AI 實作者必守）：
- **服務模組**只允許建構 `AssistSpec`（純資料），**禁止**直接呼叫 provider 或
  import 任何 LLM 相關程式碼。
- **UI 層**負責觸發：任何帶有 `AssistSpec` 的查詢輸入框提供統一快捷鍵
  （規劃 `Ctrl-A`）切換成自然語言模式，送出後以 `runAssist` 產生 DSL 回填輸入框，
  **使用者按 Enter 前可以檢視與修改**——LLM 產物永遠不直接執行。
- **Provider 實作**放在 `Core/Assist.hs`。第一個 provider 是 Gemini
  （REST `models/<model>:generateContent`，API key 來自環境變數 `GEMINI_API_KEY`，
  模型可用 `GCP_TOOL_ASSIST_MODEL` 覆寫，預設 `gemini-2.5-flash`）。
  未來要加 Claude/OpenAI/本地模型，只需新增一個回傳 `AssistProvider` 的函式。
- 隱私：只送出使用者輸入的自然語言、`asInstruction` 與明確列出的 `atContext`；
  **禁止**把 log 內容、資源清單等查詢結果自動附進 prompt。

---

## 8. 認證與設定

### 8.1 認證（`Core/Auth.hs`）
- v1 策略：`gcloud auth print-access-token` 取 token，**快取於記憶體 50 分鐘**，
  過期或收到 401 時重新取得。啟動時呼叫一次以 fail-fast（未登入 → 顯示
  「請先 gcloud auth login」後離開）。
- 這是全專案唯一「必用 gcloud」的地方。v2 可改讀 ADC JSON + 自行 refresh，介面不變
  （`gcToken :: IO Token` 已抽象）。

### 8.2 設定檔 `~/.config/gcp-tool/config.yaml`
```yaml
project: my-default-project      # 未設定則取 gcloud config get-value project
read_only: false
disabled_modules: []
poll_override:                    # 覆寫個別 view 的輪詢秒數；0 = 停用輪詢
  compute.instances: 60
```

---

## 9. 測試策略

- **模組測試（必寫）**：每個模組附 `test/Fixtures/<service>/*.json`
  （真實 API 回應，去除敏感值），測「JSON → [Row] 解析」與 filter 組字串邏輯。
  模組的純解析函式必須從 `rvFetch` 中拆出來獨立可測（例如 `parseInstances :: Value -> [Row]`）。
- **Core 測試**：Http 的重試/錯誤轉型（用 fake runner）、Registry 唯一性檢查。
- **UI 冒煙測試**：brick 的 `renderWidget` 或直接對 AppState reducer
  （事件 → 狀態轉移的純函式部分）做單元測試；不做終端截圖測試。
- CI：`cabal build all -Werror` + `cabal test`；格式用 fourmolu，`-Wall -Werror`。

---

## 10. 給 AI 實作者的規範（AI Implementation Contract）

任何 AI 在此 codebase 工作時必須遵守：

1. **不得修改 `Core/Types.hs` 的既有欄位語意**。要加能力只能「新增選填欄位＋預設值」
   並同步更新本文件 §4.2。
2. **依賴方向**（§3.1）違反即重做：Services 不碰 UI；UI 不碰 Services。
3. **`EventM` 內禁止 IO 網路呼叫**（§5 規範 1）。
4. 模組函式回傳 `Either GcpError`，不丟例外；不在模組內自行重試（Core.Http 已做）。
5. 破壞性操作（delete/stop/cancel）必須 `actDanger = True`。
6. 資料來源一律 REST；要用 `Core.Gcloud` 必須在交付說明中列出理由。
7. 新模組必附 fixture 與解析測試（§9），無測試不合併。
8. 新增依賴套件前先確認可在 GHC 9.14.1 建置（`cabal build --dry-run`），
   並在交付說明列出新增了什麼、為什麼。
9. 遵守全域鍵位表（§6.2）；模組快捷鍵衝突以 Registry 啟動檢查 fail-fast。
10. 每完成一個模組，更新 README 的支援服務表與本文件的模組清單。
11. AI Assist（§7.3）：模組只宣告 `AssistSpec`，禁止直接呼叫 `AssistProvider`
    或在模組內 import LLM 相關程式；LLM 產生的查詢必須經使用者確認後才執行。

### 10.1 新增服務模組 SOP（交給 AI 的標準工單格式）

以「新增 Cloud SQL 模組」為例，工單應包含：

1. 讀 `docs/ARCHITECTURE.md` §4、§10。
2. 用 `curl`/API 文件確認 endpoint 與回應形狀，先把範例 JSON 存成
   `test/Fixtures/cloudsql/instances.json`。
3. 建 `src/Services/CloudSQL.hs`，實作 `cloudSqlModule`（照 §4.3 形狀），
   純解析函式獨立匯出。
4. 在 `Core/Registry.hs` 加一行註冊。
5. 寫 `test/Services/CloudSQLSpec.hs`（解析 golden test）。
6. `cabal build -Werror && cabal test` 全綠。
7. 驗收標準：啟動後 `:sql` 能列出 instance；斷網時顯示錯誤而非 crash；
   `--read-only` 下看不到危險操作。

---

## 11. 里程碑

| 階段 | 內容 | 驗收 |
|---|---|---|
| M0 骨架 | cabal 依賴、Core.Auth/Http/Types/Registry、brick 空殼 + 狀態列 | 啟動顯示 project 名 |
| M1 第一個模組 | Compute instances 唯讀表格 + Detail + 手動刷新 | `:vm` 可瀏覽 |
| M2 核心 UX | palette、`/` 過濾、導航堆疊、滑鼠、輪詢、錯誤畫面 | k9s 手感成形 |
| M3 模組擴充 | BigQuery（datasets、jobs 狀態）、Cloud Run（services、revisions） | 三服務可切換 |
| M4 Logs | LogSearch view + 資源帶入 filter + 輪詢 tail | `:logs` 可搜尋 |
| M5 操作 | Action 框架 + 確認框 + read-only 模式 | 可 start/stop VM |
| M6 AI Assist | LogSearch 接上 `Ctrl-A` 自然語言產生 filter（Gemini） | ✅ NL → filter |
| M7 Metrics | Monitoring 查詢 + sparkline（查詢輸入框同樣掛 AssistSpec） | ✅ 值 + sparkline |

---

## 12. 風險、待決事項與 TODO

### 12.1 已完成（2026-07-06）

- ✅ **資源 JSON 樹狀呈現**：`Core.Detail`（純函式，可測）把 JSON 轉為上色的
  YAML 風格樹；`rvDetailSchema :: Maybe DetailSchema` 宣告置頂欄位；
  長字串截斷至 120 字元、換行摺疊；`x` 鍵切換樹狀/原始 JSON。
- ✅ **`rvDescribe` 接上 Detail**：進入 Detail 先顯示列表快取，背景抓完整資源
  （Compute：GET selfLink；BigQuery：jobs.get / datasets.get）到達後更新。
- ✅ **Compute `fields` partial response**：列表輕量化，完整資料由 describe 補。
- ✅ **背景工作生命週期**（§5 補充規範）：所有 worker 經 `forkWorker`
  （被 killThread 時靜默退出，不送事件）；fetch 帶世代編號，過期結果整包丟棄；
  `r` = forceFetch（殺掉卡住的 worker 重來）；Tick 驅動 watchdog——
  fetch 逾時 20s 自動殺掉重試、describe 逾時重試（限使用者仍在該畫面）、
  查詢/AI 逾時 45s 報錯放手。
- ✅ **`--probe` 診斷模式**：不進 TUI，對所有註冊 view 跑一次 fetch 並計時。

### 12.2 已知問題：GHC 9.14.1 + vty 在 macOS 的間歇性 RTS 凍結

症狀：TUI 執行中偶發整個事件迴圈凍結——背景 HTTP 永不完成、`threadDelay`
永不醒來（`responseTimeout` 與 Tick 心跳同時失效）、僅鍵盤輸入存活
（vty 輸入執行緒是獨立 OS thread blocking read）。**頂列 ⏱ 時鐘凍結即此狀態**。

證據（2026-07-06 調查）：
- `--probe`（無 vty）連跑 16+ 次 fetch 全部 0.2–2.3s 成功；同一 binary 開 TUI 即間歇凍結。
- 凍結時 TCP 連線 ESTABLISHED（lsof），回應永不到；curl/REPL 同 URL 0.7s。
- 觸發放大器：pty 建立後立刻 resize（SIGWINCH 打在 vty 初始化窗口）→ 幾乎必凍結；
  延後 resize → 大幅緩解。真實終端啟動時尺寸即正確，使用者較難觸發。
- `-N2` 無效；tick 改用 C `sleep()`（safe FFI）可在部分凍結型態下維持心跳。

緩解（已實作）：C-sleep 心跳 + watchdog + `r` 強制重抓；時鐘凍結時按 `q` 重啟。
待辦：向 GHC/vty 上游回報（附 `--probe` 對照與 SIGWINCH 觸發條件）；
GHC 更新版釋出後重測。

### 12.3 輸入與 Detail 導覽增強（2026-07-06）

- ✅ **Detail 頁內搜尋**：`/` 開搜尋列、Enter 送出，命中行高亮（目前命中強底色），
  `n`/`N` 循環命中並絕對捲動定位（每行高度 1，`vScrollToBeginning`+`vScrollBy`），
  `Esc` 清除高亮。純函式 `Core.Detail.{displayLines,matchLines}` 保證搜尋索引與渲染一致。
- ✅ **Detail 翻頁/跳轉**：PageUp/PageDown、`Ctrl-D`/`Ctrl-U` 半頁、`g`/`Home` 跳頂、
  `G`/`End` 跳底（`vScrollToBeginning`/`vScrollToEnd`）。
- ✅ **Palette 自動補全**：`:` 輸入時即時顯示符合前綴的別名候選；`Tab` 補到最長共同前綴
  （唯一候選則補滿）。`Core.Json.commonPrefix` + `UI.State.paletteCandidates`。
- ✅ **一鍵清除輸入**：`Ctrl-U` 在 palette / 過濾 / 查詢 / Detail 搜尋框皆清空整個輸入
  （不受游標位置影響，比 brick 內建的 killToBOL 更明確）。

### 12.4 巢狀資源鑽入（drill-down）與 i/Enter 分流（2026-07-06）

- ✅ **`rvDrill :: Maybe Drill`**（`Core.Types`）：資源可宣告一個子資源。
  `Drill { drillLabel, drillInto :: Row -> ResourceView }`——`drillInto` 以 closure
  帶入父列識別資訊，回傳已 scoped 的子 view，其 `rvId` 含父 scope
  （如 `bigquery.tables@AIA_test`）以區分快取。
- ✅ **i / Enter 分流**：`i` = info，一律開 JSON detail；`Enter` = 有 `rvDrill` 則
  鑽入子資源（`datasets → tables`），否則等同 `i`。滑鼠點選列同 `Enter`。
- ✅ **動態 view 解析**：`St.stDrilled` 存放鑽入時建構的子 view，`findView` =
  `stDrilled <|> stViews`；所有 fetch/渲染改走 `findView`。鑽入用 `pushScreen`
  （Esc 可逐層返回），快取按子 `rvId` 保留。
- ✅ **BigQuery tables**：`datasetsView.rvDrill` → `tablesForDataset`（tables.list，
  欄位 TABLE/TYPE/CREATED）；`i` 走 tables.get 顯示 schema/numRows/numBytes。
- 資料路徑以 `gcp-tool --probe` 驗證：`datasets`（106）→ 鑽入 `AIA_test` →
  `tables`（8 rows）。`--probe` 會自動對可鑽入的 view 再跑一次子 view fetch。
- ⚠️ 本次 TUI 視覺驗證受 §12.2 RTS 凍結阻擋（測試機當下 100% 重現，時鐘凍結、
  切換後 fetch 全 0；`--probe` 無 vty 則全部正常）。試過 `-V0`、`-N1` 皆無效，
  確認為上游 GHC 9.14.1 問題，非本功能迴歸（切換前的快取渲染與鑽入 hint 皆正常）。

### 12.5 命令選單（VSCode Ctrl-P 風格，2026-07-07）

- ✅ **浮動選單覆蓋層**：palette 從底部 prompt 改為置中浮動視窗（`UI.Views.paletteLayer`，
  於 `drawUI` 以最上層 overlay 疊出，含輸入列 + 即時過濾候選清單 + footer 提示）。
  `Mode.MPalette` 由 `E.Editor` 換成 `PaletteState { plEditor, plSel }`（保存反白索引）。
- ✅ **引導符號（sigil）模式**：`:` 模組（所有 ResourceView + QueryView）、`>` 指令
  （refresh / help / quit）、`@` 動作（目前表格 view 的 `rvActions`，唯讀模式為空）、
  `%` 專案（切換 GCP 專案，見下）。符號存於 `PaletteState.plSigil`（**不進輸入框**，只顯示於
  輸入列左側提示，避免符號重複顯示）；`plEditor` 只存過濾字串。空過濾時輸入符號即切換模式
  （`isPaletteSigil`），空過濾時 Backspace 退回 `:` 模組模式。各類別命名空間互不混用。
  `paletteItems :: St -> Char -> Text -> [PaletteItem]` 以 (符號, 過濾字串) 產生候選。
- ✅ **開啟鍵全域化**：`:`（模組）、`%`（專案）、`Ctrl-P`（VSCode）從 Table / Detail（非搜尋中）/
  Query（非輸入中）皆可叫出（`canOpenPalette` + `paletteOpenKey` + `openSigil`）；開啟時
  `plSigil` 設為對應模式、輸入框留空並列出該類別全部。`%` 已加入 `Core.Registry.globalKeys`
  防模組 Action 佔用。
- ✅ **模糊過濾與排序**（`fuzzyScore` + `rankItems`，純函式、有測試）：不分大小寫子序列
  比對，分數為略過字元數（前綴命中 = 0），依 (分數, 標籤長度) 排序。比對目標為
  `piLabel <> " " <> piHint`（含別名），故 `vm`→compute、`logs`→logging 皆命中。
- ✅ **操作**：↑↓ / Ctrl-N,P 移動（循環）、Enter 執行反白項、Tab 補全到反白項（保留 sigil）、
  Ctrl-U 清空、Esc 取消。輸入改變時反白回到第一項。
- ✅ **`%` 專案切換器（取代舊 `:project <id>` 混用設計）**：舊版把 `project <id>` 以自由文字
  特例混進 `:` 模組選單，指令與模組導覽混用；現拆為獨立 `%` 模式。`%` 進入時懶載入專案
  清單（`Core.Auth.listProjects` = `gcloud projects list --format=value(projectId)`，經
  `forkWorker` 背景抓取，`ProjectsDone` 事件回填 `St.stProjects :: ProjectList`
  ＝`PLUnloaded/PLLoading/PLReady/PLFailed`，只抓一次、跨切換保留快取）。清單以模糊過濾挑選、
  Enter 即切換；載入前/失敗時 UI 顯示狀態，且可直接輸入清單外的 ID 後 Enter 切換。目前專案
  標「← 目前」。`execPalette` 已移除 `project ` 前綴特例。
- ✅ 純邏輯（`paletteSigil` / `fuzzyScore` / `rankItems`）以 `testPalette` 覆蓋（含 `%` sigil）；
  `listProjects` 的 gcloud 格式已對真實帳號驗證；TUI 視覺驗證同受 §12.2 RTS 凍結限制。

### 12.6 新增服務模組（2026-07-07）

一次新增六個模組（共 ~13 個 view），全部以 `gcp-tool --probe` 對 `cacafly-poc` 真實 API 驗證。

**模組清單**（`Core.Registry.allModules` 排序）：
- `Services.Network`（VPC 家族，見下設計決策）：`network.networks` / `network.subnets` /
  `network.firewalls` / `network.routers` / `network.nat`。
- `Services.LoadBalancing`：`lb.forwardingRules`（前端，別名 `lb`）、`lb.targetProxies`
  （HTTPS/HTTP target proxies，別名 `tp`/`proxies`；HTTPS 標綠、HTTP 標黃）、`lb.backendServices`。
- `Services.CloudSQL`：`cloudsql.instances`（Enter 鑽入 `cloudsql.databases@<inst>`）。
- `Services.CloudFunctions`：`cloudfunctions.functions`（Cloud Run functions；與 `run.services`
  不同，前者 Cloud Functions API v2、後者 Cloud Run Admin v2）。
- `Services.ArtifactRegistry`：`artifactregistry.repositories`（Enter 鑽入
  `artifactregistry.packages@<repo>`＝該 repo 內的套件/映像檔名稱，Docker 路徑 `%2F` 還原為 `/`）。
- `Services.CloudBuild`：`cloudbuild.builds`（近 100 筆，不追分頁）、`cloudbuild.triggers`。

**決策一：網路家族「單一模組、多個平行 view + 選擇性巢狀」（非全部塞進一個 network view）。**
理由：networks/subnets/firewalls/routers/nat 都屬 compute API，維運上多以「跨全網瀏覽」為主
（k9s 心智：`:subnets` 直接看全部），故各為獨立頂層 view（各有別名），程式碼則同置一個
`Network.hs` 以共用 compute base URL 與解析 helper。巢狀（`rvDrill`）只加在親子關係強、
子資源脫離親資源即失去意義處：`networks → 該網路 subnets`（server-side `filter=network=...`）、
`routers → 該 router 的 nats`。Cloud NAT 無獨立 list API，於 `routers[].nats[]` 攤平成獨立列
（`network.nat`），rowKey = `router/nat` 保唯一。→ 兼顧「平面快速存取」與「情境式下鑽」。

**決策二：以「衍生欄位 + 狀態著色 + Detail 置頂」把巢狀 JSON 濃縮成直觀列表（無需改核心）。**
- **狀態著色**（`CellStatus` + `StatusKind`）：每個資源的健康/狀態對映顏色，列表一眼可掃──
  SQL `RUNNABLE`、function `ACTIVE`、build `SUCCESS/FAILURE/WORKING`、firewall `ALLOW/DENY/DISABLED`。
- **衍生摘要欄位**：把深層 JSON 濃縮成一格──firewall 的 `allowed[]` → `fmtRules` = `tcp:22,80`；
  Artifact Registry `sizeBytes` → `fmtBytes` = `173.3 MB`；build 時長 → `fmtDuration` = `1m53s`；
  router 的 `nats`/`interfaces` 數量；LB forwarding rule 的 IP+PORTS+TARGET。
- **`rvDetailSchema` 置頂**：Detail 頁把每個資源最關鍵欄位排到最前（如 build 的
  status/source/steps/images/timing）。
- 共用純函式 `Core.Fmt.fmtBytes`、`Core.Json.aggregated`（compute aggregatedList 展平成
  (scope, item)，供 global 資源從 scope 鍵推導範圍）、`Core.Json.jBool`。
- 尚未做（未來介面強化）：Detail 頂端「摘要卡片」、資源關聯圖、跨資源反查（如某 subnet 的 VM）。

**驗證**：`--probe` 全綠（AR 19、subnets 156、firewalls 71、builds 100、functions 8…）；
各 parser + `fmtBytes`/`fmtRules`/`fmtDuration` 以真實擷取的 fixture 加 golden test
（`testNewModules` / `testFmtBytesDuration`）。註：Artifact Registry v1 `repositories.list`
不支援 `locations/-`，需先列 locations 再並行 fan-out（`mapConcurrently`，forkIO+MVar）。

### 12.7 離開確認（2026-07-07）

- ✅ 按 `q` 不再直接退出，改推入 `ScrQuitConfirm` 確認對話框（`askQuit`，已顯示則不重複疊加）；
  `y`/`Enter`/`q` 確認離開，`n`/`Esc` 取消。Table / Detail / Query 三處 `q` 皆走此流程。
  沿用 `ScrConfirm` 的 overlay 模式（`baseScreen` 剝離、`drawUI` 疊 `quitLayer`）。
  註：palette `>quit` 指令仍為直接 `halt`（屬明確意圖）；Help 內的 `q` 仍是關閉 Help。

### 12.8 疊加式（nested）表格過濾（2026-07-07）

- ✅ `/` 過濾改為**空白分隔的多關鍵字 AND**（`UI.State.filterRows`）：每個關鍵字都要命中
  某欄位才保留該列，各關鍵字可命中不同欄位（整列合併成一個 haystack 比對）。
  這即是「先搜一次、再對結果疊加下一個關鍵字」的 nested 過濾。
- ✅ `/` 開啟時**帶入目前過濾字串加一個空白**，游標置尾，直接接續輸入下一層關鍵字。
- ✅ 編輯語意改為「預覽 / 提交 / 還原」（`previewFilter` / `commitFilter` / `revertFilter`）：
  輸入時只即時預覽（不動已提交的過濾字串），**Enter 才提交**、**Esc 還原**成開啟前狀態，
  讓疊加中的關鍵字可隨時取消。正常模式下 `Esc`（過濾非空）＝一次清掉整串。
- ✅ 目前套用的過濾以**麵包屑**顯示於頂列（`⧉ a › b`，多層以 › 分隔），nested 狀態一目了然。
- ✅ `filterRows` 為純函式，以 `testNestedFilter` 覆蓋（單 token、多 token AND、跨欄位、
  大小寫、多餘空白）。

### 12.9 未來 TODO

- Detail 樹狀節點折疊/展開（目前全展開）。
- Monitoring 分頁與 PromQL（`timeSeries:query`）。
- BigQuery jobs 加 `stateFilter` 快速鍵（RUNNING only）。
- 查詢輸入框（logs/metrics filter）的語法自動補全（目前僅 palette 有補全）。
- tables 再鑽入：table → 資料預覽（tabledata.list）。
- BigQuery jobs 列表量大：必須用 `maxResults` + `stateFilter`，只抓近期 job。
- Compute `aggregatedList` 回應巨大：用 `fields` partial response 減量。
- 多帳號（非只多專案）切換：v1 不做，依賴 gcloud 目前的 active account。
- Windows 支援：`vty-crossplatform` 理論可行，非目標平台，不驗證。
