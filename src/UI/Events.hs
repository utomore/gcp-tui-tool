-- | 事件處理。硬規範（架構文件 §5）：EventM 內禁止網路 IO，
-- 所有抓取/操作都 forkIO 執行，結果經 BChan 回到 UI。
module UI.Events
  ( handleEvent
  , startFetch
  ) where

import Brick (BrickEvent (..), EventM, halt, nestEventM, viewportScroll, vScrollBy)
import Brick.BChan (BChan, writeBChan)
import Brick.Widgets.Edit qualified as E
import Brick.Widgets.List qualified as L
import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Exception
  ( AsyncException
  , SomeAsyncException
  , SomeException
  , fromException
  , try
  )
import Control.Monad (forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Class (get, gets, modify, put)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, diffUTCTime)
import Data.Vector qualified as V
import Graphics.Vty qualified as Vty

import Core.Error (GcpError (..), renderError)
import Core.Json (tshow)
import Core.Types
import UI.State

-- | 逾時門檻：超過就 killThread 並（對 fetch）自動重試。
-- 背景：連線層偶爾會 wedge（回應永不到、responseTimeout 也不觸發），
-- watchdog 是最後防線，讓 TUI 永遠能自癒。
fetchTimeout, queryTimeout :: NominalDiffTime
fetchTimeout = 20
queryTimeout = 45

-- | 統一的背景 worker：捕捉一般例外轉成事件；
-- 被 killThread（async exception）時靜默退出、不送事件。
forkWorker :: BChan GcpEvent -> IO (Either GcpError a) -> (Either GcpError a -> GcpEvent) -> IO ThreadId
forkWorker chan act mk = forkIO $ do
  r <- try act
  case r of
    Right v -> writeBChan chan (mk v)
    Left e
      | isAsyncException e -> pure ()
      | otherwise -> writeBChan chan (mk (Left (HttpError 0 (tshow e))))
  where
    isAsyncException :: SomeException -> Bool
    isAsyncException e =
      isJust (fromException e :: Maybe AsyncException)
        || isJust (fromException e :: Maybe SomeAsyncException)

handleEvent :: BrickEvent Name GcpEvent -> EventM Name St ()
handleEvent = \case
  AppEvent ae -> handleApp ae
  MouseDown n b _ _ -> handleMouse n b
  VtyEvent vev -> do
    mode <- gets stMode
    case mode of
      MPalette ed -> handlePalette ed vev
      MFilter ed -> handleFilter ed vev
      MNormal -> handleNormal vev
  _ -> pure ()

-- 背景事件 -------------------------------------------------------------------

handleApp :: GcpEvent -> EventM Name St ()
handleApp = \case
  Tick now -> do
    modify (\st -> st {stNow = now})
    watchdog
    pollDue
  FetchDone vid gen res -> do
    st0 <- get
    -- 世代不符 = 已被 watchdog/手動刷新取代的舊 worker，整包丟棄
    when (Map.lookup vid (stGen st0) == Just gen) $ do
      now <- gets stNow
      modify $ \st ->
        let old = fromMaybe emptyViewData (Map.lookup vid (stData st))
            vd = case res of
              Right rows -> ViewData rows (Just now) VReady
              -- 失敗時保留舊資料顯示（stale-while-revalidate）
              Left e -> old {vdStatus = VFailed e}
         in st
              { stData = Map.insert vid vd (stData st)
              , stInFlight = Map.delete vid (stInFlight st)
              }
      refreshTopTable vid
  ActionDone vid nm res -> do
    case res of
      Right m -> setMsg False m
      Left e -> setMsg True (nm <> " 失敗：" <> renderError e)
    startFetch vid
  QueryDone qid res -> do
    scr <- gets topScreen
    case scr of
      ScrQuery qv qs
        | qvId qv == qid -> case res of
            Right rows ->
              updateQuery
                qs
                  { qsList = L.list QueryList (V.fromList rows) 1
                  , qsBusy = Nothing
                  , qsStarted = Nothing
                  , qsFocusInput = False
                  }
            Left e -> do
              updateQuery qs {qsBusy = Nothing, qsStarted = Nothing}
              setMsg True (renderError e)
      _ -> pure ()
  DescribeDone vid key res -> do
    modify (\st -> st {stInFlight = Map.delete (vid <> "#desc") (stInFlight st)})
    scr <- gets topScreen
    case scr of
      ScrDetail vid' row _ rawMode
        | vid' == vid && rowKey row == key -> case res of
            Right full -> modify (replaceTop (ScrDetail vid' row full rawMode))
            Left e -> setMsg True ("載入完整資料失敗（顯示列表快取）：" <> renderError e)
      _ -> pure () -- 使用者已離開該畫面，丟棄結果
  AssistDone qid res -> do
    scr <- gets topScreen
    case scr of
      ScrQuery qv qs
        | qvId qv == qid -> case res of
            Right t -> do
              -- 回填輸入框讓使用者檢視；絕不直接執行（架構文件 §7.3）
              updateQuery
                qs
                  { qsEditor = E.editorText QueryEd (Just 1) t
                  , qsNlMode = False
                  , qsBusy = Nothing
                  , qsStarted = Nothing
                  , qsFocusInput = True
                  }
              setMsg False "已產生查詢語法；確認內容後按 Enter 執行"
            Left e -> do
              updateQuery qs {qsBusy = Nothing, qsStarted = Nothing}
              setMsg True ("AI 產生失敗：" <> renderError e)
      _ -> pure ()

-- | watchdog：終止逾時的背景工作；fetch 自動重試、describe/query 報錯放手。
watchdog :: EventM Name St ()
watchdog = do
  st <- get
  let stale =
        [ (k, job)
        | (k, job) <- Map.toList (stInFlight st)
        , diffUTCTime (stNow st) (jobStart job) > fetchTimeout
        ]
  forM_ stale $ \(k, job) -> do
    liftIO (void (forkIO (killThread (jobTid job))))
    if "#desc" `T.isSuffixOf` k
      then do
        modify (\s -> s {stInFlight = Map.delete k (stInFlight s)})
        -- 使用者還在該 Detail 畫面 → 重試；已離開 → 放手
        scr <- gets topScreen
        case scr of
          ScrDetail vid row _ _
            | vid <> "#desc" == k -> do
                setMsg False "載入完整資料逾時，重試中…"
                startDescribe vid row
          _ -> pure ()
      else do
        setMsg False ("回應逾時，自動重試：" <> k)
        forceFetch k
  case topScreen st of
    ScrQuery _ qs
      | Just (t0, tid) <- qsStarted qs
      , diffUTCTime (stNow st) t0 > queryTimeout -> do
          liftIO (void (forkIO (killThread tid)))
          updateQuery qs {qsBusy = Nothing, qsStarted = Nothing}
          setMsg True "查詢逾時，請再試一次（Enter）"
    _ -> pure ()

-- | 輪詢：只看目前可見的 view（架構文件 §5 規範 5）。
pollDue :: EventM Name St ()
pollDue = do
  st <- get
  case topScreen st of
    ScrTable vid _ _
      | Just rv <- Map.lookup vid (stViews st)
      , Just sec <- rvPollSec rv
      , not (Map.member vid (stInFlight st))
      , Just t <- Map.lookup vid (stData st) >>= vdFetchedAt
      , diffUTCTime (stNow st) t > fromIntegral sec ->
          startFetch vid
    _ -> pure ()

refreshTopTable :: Text -> EventM Name St ()
refreshTopTable vid = modify $ \st ->
  case topScreen st of
    ScrTable v l flt
      | v == vid ->
          let rows = maybe [] vdRows (Map.lookup vid (stData st))
           in replaceTop (ScrTable v (rebuildList flt rows l) flt) st
    _ -> st

-- | 發起背景抓取（同一 view 已有進行中的 fetch 就不重複發）。
startFetch :: Text -> EventM Name St ()
startFetch vid = do
  st <- get
  when (not (Map.member vid (stInFlight st))) (forceFetch vid)

-- | 強制抓取：終止既有 worker、換新世代重來（手動刷新 / watchdog 重試）。
forceFetch :: Text -> EventM Name St ()
forceFetch vid = do
  st <- get
  case Map.lookup vid (stViews st) of
    Nothing -> pure ()
    Just rv -> do
      forM_ (Map.lookup vid (stInFlight st)) $ \job ->
        liftIO (void (forkIO (killThread (jobTid job))))
      let gen = 1 + Map.findWithDefault 0 vid (stGen st)
      tid <- liftIO (forkWorker (stChan st) (rvFetch rv (stCtx st)) (FetchDone vid gen))
      put
        st
          { stGen = Map.insert vid gen (stGen st)
          , stInFlight = Map.insert vid (Job gen (stNow st) tid) (stInFlight st)
          , stData =
              Map.alter
                (Just . (\vd -> vd {vdStatus = VLoading}) . fromMaybe emptyViewData)
                vid
                (stData st)
          }

runActionNow :: Text -> Action -> Row -> EventM Name St ()
runActionNow vid act row = do
  st <- get
  setMsg False ("執行中：" <> actName act)
  liftIO . void $
    forkWorker (stChan st) (actRun act (stCtx st) row) (ActionDone vid (actName act))

-- 滑鼠 -----------------------------------------------------------------------

handleMouse :: Name -> Vty.Button -> EventM Name St ()
handleMouse n b = do
  scr <- gets topScreen
  case (n, b, scr) of
    (RowClick i, Vty.BLeft, ScrTable vid l flt)
      -- 點已選取的列 = 開啟詳細；點其他列 = 選取
      | L.listSelected l == Just i -> enterDetail
      | otherwise -> modify (replaceTop (ScrTable vid (L.listMoveTo i l) flt))
    (_, Vty.BScrollUp, ScrTable {}) -> navList (L.listMoveBy (-3))
    (_, Vty.BScrollDown, ScrTable {}) -> navList (L.listMoveBy 3)
    (_, Vty.BScrollUp, ScrDetail {}) -> vScrollBy (viewportScroll DetailVP) (-3)
    (_, Vty.BScrollDown, ScrDetail {}) -> vScrollBy (viewportScroll DetailVP) 3
    (RowClick i, Vty.BLeft, ScrQuery qv qs)
      | L.listSelected (qsList qs) == Just i
      , Just (_, row) <- L.listSelectedElement (qsList qs) ->
          pushScreen (ScrDetail (qvId qv) row (rowRaw row) False)
      | otherwise ->
          updateQuery qs {qsList = L.listMoveTo i (qsList qs), qsFocusInput = False}
    (_, Vty.BScrollUp, ScrQuery _ qs) ->
      updateQuery qs {qsList = L.listMoveBy (-3) (qsList qs)}
    (_, Vty.BScrollDown, ScrQuery _ qs) ->
      updateQuery qs {qsList = L.listMoveBy 3 (qsList qs)}
    _ -> pure ()

-- 鍵盤（一般模式） ------------------------------------------------------------

handleNormal :: Vty.Event -> EventM Name St ()
handleNormal (Vty.EvKey key mods) = do
  modify (\st -> st {stMsg = Nothing})
  scr <- gets topScreen
  case scr of
    ScrQuery qv qs -> handleQueryKey qv qs key mods
    ScrConfirm vid act row -> case key of
      Vty.KChar 'y' -> popScreen >> runActionNow vid act row
      Vty.KEnter -> popScreen >> runActionNow vid act row
      Vty.KChar 'n' -> popScreen
      Vty.KEsc -> popScreen
      _ -> pure ()
    ScrHelp
      | key `elem` [Vty.KEsc, Vty.KChar 'q', Vty.KChar '?'] -> popScreen
      | otherwise -> pure ()
    ScrDetail vid row content rawMode -> case key of
      Vty.KEsc -> popScreen
      Vty.KChar 'q' -> halt
      Vty.KChar 'x' -> modify (replaceTop (ScrDetail vid row content (not rawMode)))
      Vty.KChar 'j' -> vScrollBy (viewportScroll DetailVP) 1
      Vty.KChar 'k' -> vScrollBy (viewportScroll DetailVP) (-1)
      Vty.KDown -> vScrollBy (viewportScroll DetailVP) 1
      Vty.KUp -> vScrollBy (viewportScroll DetailVP) (-1)
      Vty.KPageDown -> vScrollBy (viewportScroll DetailVP) 20
      Vty.KPageUp -> vScrollBy (viewportScroll DetailVP) (-20)
      _ -> pure ()
    ScrTable vid l flt -> case key of
      Vty.KChar 'q' -> halt
      Vty.KChar '?' -> pushScreen ScrHelp
      Vty.KChar ':' ->
        modify (\st -> st {stMode = MPalette (E.editorText PaletteEd (Just 1) "")})
      Vty.KChar '/' ->
        modify (\st -> st {stMode = MFilter (E.editorText FilterEd (Just 1) flt)})
      Vty.KChar 'r' -> forceFetch vid -- 強制：卡住的 fetch 也能重來
      Vty.KEsc
        | not (T.null flt) -> setTableFilter ""
        | otherwise -> popScreen
      Vty.KEnter -> enterDetail
      Vty.KChar 'j' -> navList (L.listMoveBy 1)
      Vty.KChar 'k' -> navList (L.listMoveBy (-1))
      Vty.KDown -> navList (L.listMoveBy 1)
      Vty.KUp -> navList (L.listMoveBy (-1))
      Vty.KPageDown -> navList (L.listMoveBy 15)
      Vty.KPageUp -> navList (L.listMoveBy (-15))
      Vty.KChar 'g' -> navList (L.listMoveTo 0)
      Vty.KHome -> navList (L.listMoveTo 0)
      Vty.KChar 'G' -> navList gotoEnd
      Vty.KEnd -> navList gotoEnd
      Vty.KChar c -> tryAction vid l c
      _ -> pure ()
  where
    gotoEnd lst = L.listMoveTo (max 0 (V.length (L.listElements lst) - 1)) lst
handleNormal _ = pure ()

tryAction :: Text -> L.List Name Row -> Char -> EventM Name St ()
tryAction vid l c = do
  st <- get
  case Map.lookup vid (stViews st) of
    Just rv
      | not (gcReadOnly (stCtx st))
      , Just act <- lookup c [(actKey a, a) | a <- rvActions rv]
      , Just (_, row) <- L.listSelectedElement l ->
          if actDanger act
            then pushScreen (ScrConfirm vid act row)
            else runActionNow vid act row
    _ -> pure ()

-- | 開啟 Detail：先顯示列表快取的 JSON，背景呼叫 rvDescribe 補完整資料。
enterDetail :: EventM Name St ()
enterDetail = do
  scr <- gets topScreen
  case scr of
    ScrTable vid l _
      | Just (_, row) <- L.listSelectedElement l -> do
          pushScreen (ScrDetail vid row (rowRaw row) False)
          startDescribe vid row
    _ -> pure ()

-- | 背景抓取單一資源的完整 JSON（rvDescribe）。
startDescribe :: Text -> Row -> EventM Name St ()
startDescribe vid row = do
  st <- get
  case Map.lookup vid (stViews st) of
    Nothing -> pure ()
    Just rv -> do
      tid <-
        liftIO $
          forkWorker
            (stChan st)
            (rvDescribe rv (stCtx st) row)
            (DescribeDone vid (rowKey row))
      modify $ \s ->
        s
          { stInFlight =
              Map.insert (vid <> "#desc") (Job 0 (stNow st) tid) (stInFlight s)
          }

navList :: (L.List Name Row -> L.List Name Row) -> EventM Name St ()
navList f = modify $ \st -> case topScreen st of
  ScrTable vid l flt -> replaceTop (ScrTable vid (f l) flt) st
  _ -> st

-- 查詢畫面（logs 等 QueryView） -------------------------------------------------

handleQueryKey :: QueryView -> QueryState -> Vty.Key -> [Vty.Modifier] -> EventM Name St ()
handleQueryKey qv qs key mods
  | qsFocusInput qs = case key of
      Vty.KEsc -> updateQuery qs {qsFocusInput = False}
      Vty.KEnter -> submitQuery qv qs
      Vty.KChar 'a'
        | Vty.MCtrl `elem` mods ->
            if isJust (qvAssist qv)
              then updateQuery qs {qsNlMode = not (qsNlMode qs)}
              else setMsg True "此查詢畫面未提供 AI 模式"
      _ -> do
        (ed', _) <-
          nestEventM
            (qsEditor qs)
            (E.handleEditorEvent (VtyEvent (Vty.EvKey key mods) :: BrickEvent Name GcpEvent))
        updateQuery qs {qsEditor = ed'}
  | otherwise = case key of
      Vty.KEsc -> popScreen
      Vty.KChar 'q' -> halt
      Vty.KChar 'e' -> updateQuery qs {qsFocusInput = True}
      Vty.KChar '/' -> updateQuery qs {qsFocusInput = True}
      Vty.KChar 'i' -> updateQuery qs {qsFocusInput = True}
      Vty.KChar 'r' -> case qsLastQuery qs of
        Just q -> runQuery qv qs q
        Nothing -> updateQuery qs {qsFocusInput = True}
      Vty.KEnter -> case L.listSelectedElement (qsList qs) of
        Just (_, row) -> pushScreen (ScrDetail (qvId qv) row (rowRaw row) False)
        Nothing -> pure ()
      Vty.KChar 'j' -> qnav (L.listMoveBy 1)
      Vty.KChar 'k' -> qnav (L.listMoveBy (-1))
      Vty.KDown -> qnav (L.listMoveBy 1)
      Vty.KUp -> qnav (L.listMoveBy (-1))
      Vty.KPageDown -> qnav (L.listMoveBy 15)
      Vty.KPageUp -> qnav (L.listMoveBy (-15))
      Vty.KChar 'g' -> qnav (L.listMoveTo 0)
      Vty.KChar 'G' -> qnav (\l -> L.listMoveTo (max 0 (V.length (L.listElements l) - 1)) l)
      _ -> pure ()
  where
    qnav f = updateQuery qs {qsList = f (qsList qs)}

updateQuery :: QueryState -> EventM Name St ()
updateQuery qs' = modify $ \st -> case topScreen st of
  ScrQuery qv _ -> replaceTop (ScrQuery qv qs') st
  _ -> st

-- | Enter：一般模式直接查詢；AI 模式先請 provider 產生查詢語法回填。
submitQuery :: QueryView -> QueryState -> EventM Name St ()
submitQuery qv qs
  | isJust (qsBusy qs) = pure ()
  | otherwise = do
      let input = T.strip (T.concat (E.getEditContents (qsEditor qs)))
      if qsNlMode qs
        then do
          st <- get
          case (gcAssist (stCtx st), qvAssist qv) of
            (Nothing, _) -> setMsg True "AI 模式需要設定 GEMINI_API_KEY 環境變數"
            (_, Nothing) -> setMsg True "此查詢畫面未提供 AI 模式"
            (Just provider, Just spec)
              | T.null input -> setMsg True "請先輸入自然語言描述"
              | otherwise -> do
                  let task =
                        AssistTask
                          { atSpec = spec
                          , atInput = input
                          , atContext = [("project", gcProject (stCtx st))]
                          }
                  tid <-
                    liftIO $
                      forkWorker (stChan st) (runAssist provider task) (AssistDone (qvId qv))
                  updateQuery
                    qs
                      { qsBusy = Just "AI 產生查詢中…"
                      , qsStarted = Just (stNow st, tid)
                      }
        else runQuery qv qs input

runQuery :: QueryView -> QueryState -> Text -> EventM Name St ()
runQuery qv qs input = do
  st <- get
  tid <- liftIO (forkWorker (stChan st) (qvRun qv (stCtx st) input) (QueryDone (qvId qv)))
  updateQuery
    qs
      { qsBusy = Just "查詢中…"
      , qsStarted = Just (stNow st, tid)
      , qsLastQuery = Just input
      }

-- Command palette -------------------------------------------------------------

handlePalette :: E.Editor Text Name -> Vty.Event -> EventM Name St ()
handlePalette ed vev = case vev of
  Vty.EvKey Vty.KEsc [] -> modify (\st -> st {stMode = MNormal})
  Vty.EvKey Vty.KEnter [] -> do
    modify (\st -> st {stMode = MNormal})
    execPalette (T.strip (T.concat (E.getEditContents ed)))
  _ -> do
    (ed', _) <- nestEventM ed (E.handleEditorEvent (VtyEvent vev :: BrickEvent Name GcpEvent))
    modify (\st -> st {stMode = MPalette ed'})

execPalette :: Text -> EventM Name St ()
execPalette input
  | T.null input = pure ()
  | Just rest <- T.stripPrefix "project " input = switchProject (T.strip rest)
  | otherwise = do
      st <- get
      case Map.lookup input (stAliases st) of
        Nothing -> setMsg True ("找不到 view：" <> input <> "（按 ? 查看清單）")
        Just tid
          | Map.member tid (stViews st) -> switchView tid
          | otherwise -> case Map.lookup tid (stQueries st) of
              Just qv -> pushScreen (ScrQuery qv newQueryState)
              Nothing -> setMsg True ("找不到 view：" <> input)

-- | 切換到某個 view：重設導航堆疊並刷新。
switchView :: Text -> EventM Name St ()
switchView vid = do
  modify $ \st ->
    let rows = maybe [] vdRows (Map.lookup vid (stData st))
     in st {stScreens = [ScrTable vid (mkList "" rows) ""]}
  startFetch vid

switchProject :: Text -> EventM Name St ()
switchProject p = do
  st <- get
  let vid = fromMaybe (fallbackVid st) (screenViewId (topScreen st))
  -- 舊專案的 worker 全部終止（結果已無意義）
  forM_ (Map.elems (stInFlight st)) $ \job ->
    liftIO (void (forkIO (killThread (jobTid job))))
  put
    st
      { stCtx = (stCtx st) {gcProject = p}
      , stData = Map.empty -- 清空快取，全部重抓
      , stInFlight = Map.empty
      }
  setMsg False ("已切換專案：" <> p)
  switchView vid
  where
    fallbackVid st = case Map.keys (stViews st) of
      (v : _) -> v
      [] -> ""

-- 過濾 -------------------------------------------------------------------------

handleFilter :: E.Editor Text Name -> Vty.Event -> EventM Name St ()
handleFilter ed vev = case vev of
  Vty.EvKey Vty.KEsc [] -> do
    modify (\st -> st {stMode = MNormal})
    setTableFilter "" -- Esc = 清除過濾
  Vty.EvKey Vty.KEnter [] -> modify (\st -> st {stMode = MNormal})
  _ -> do
    (ed', _) <- nestEventM ed (E.handleEditorEvent (VtyEvent vev :: BrickEvent Name GcpEvent))
    modify (\st -> st {stMode = MFilter ed'})
    setTableFilter (T.strip (T.concat (E.getEditContents ed'))) -- 即時過濾

setTableFilter :: Text -> EventM Name St ()
setTableFilter flt = modify $ \st -> case topScreen st of
  ScrTable vid l _ ->
    let rows = maybe [] vdRows (Map.lookup vid (stData st))
     in replaceTop (ScrTable vid (rebuildList flt rows l) flt) st
  _ -> st

-- 小工具 ------------------------------------------------------------------------

pushScreen :: Screen -> EventM Name St ()
pushScreen s = modify (\st -> st {stScreens = s : stScreens st})

popScreen :: EventM Name St ()
popScreen = modify $ \st -> case stScreens st of
  (_ : rest@(_ : _)) -> st {stScreens = rest}
  _ -> st

setMsg :: Bool -> Text -> EventM Name St ()
setMsg isErr m = modify (\st -> st {stMsg = Just (isErr, m)})
