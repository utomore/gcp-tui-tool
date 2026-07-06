-- | 事件處理。硬規範（架構文件 §5）：EventM 內禁止網路 IO，
-- 所有抓取/操作都 forkIO 執行，結果經 BChan 回到 UI。
module UI.Events
  ( handleEvent
  , startFetch
  ) where

import Brick
  ( BrickEvent (..)
  , EventM
  , halt
  , nestEventM
  , viewportScroll
  , vScrollBy
  , vScrollToBeginning
  , vScrollToEnd
  )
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
import Data.Text.Zipper (gotoEOF)
import Data.Time (NominalDiffTime, diffUTCTime)
import Data.Vector qualified as V
import Graphics.Vty qualified as Vty

import Core.Detail (displayLines, matchLines)
import Core.Error (GcpError (..), renderError)
import Core.Json (commonPrefix, tshow)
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
      ScrDetail dt
        | dtVid dt == vid && rowKey (dtRow dt) == key -> case res of
            Right full -> do
              -- 內容變了，依現有搜尋字串重算命中（游標夾回範圍）
              st <- get
              let ls = displayLines (dtRaw dt) (detailPinned st vid) full
                  ms = matchLines (dtQuery dt) ls
                  dt' =
                    dt
                      { dtContent = full
                      , dtMatches = ms
                      , dtCursor = clampCursor ms (dtCursor dt)
                      }
              modify (replaceTop (ScrDetail dt'))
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
          ScrDetail dt
            | dtVid dt <> "#desc" == k -> do
                setMsg False "載入完整資料逾時，重試中…"
                startDescribe (dtVid dt) (dtRow dt)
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
      | Just rv <- findView st vid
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
  case findView st vid of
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
      -- 點已選取的列 = Enter（鑽入或開 JSON）；點其他列 = 選取
      | L.listSelected l == Just i -> enterOrDrill
      | otherwise -> modify (replaceTop (ScrTable vid (L.listMoveTo i l) flt))
    (_, Vty.BScrollUp, ScrTable {}) -> navList (L.listMoveBy (-3))
    (_, Vty.BScrollDown, ScrTable {}) -> navList (L.listMoveBy 3)
    (_, Vty.BScrollUp, ScrDetail {}) -> vScrollBy (viewportScroll DetailVP) (-3)
    (_, Vty.BScrollDown, ScrDetail {}) -> vScrollBy (viewportScroll DetailVP) 3
    (RowClick i, Vty.BLeft, ScrQuery qv qs)
      | L.listSelected (qsList qs) == Just i
      , Just (_, row) <- L.listSelectedElement (qsList qs) ->
          pushScreen (ScrDetail (newDetail (qvId qv) row (rowRaw row)))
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
    ScrDetail dt
      | Just ed <- dtSearchEd dt -> handleDetailSearch dt ed key mods
      | otherwise -> case key of
          Vty.KEsc
            | not (T.null (dtQuery dt)) -> -- Esc 先清除搜尋高亮，再返回
                modify (replaceTop (ScrDetail dt {dtQuery = "", dtMatches = [], dtCursor = 0}))
            | otherwise -> popScreen
          Vty.KChar 'q' -> halt
          Vty.KChar 'x' -> toggleDetailRaw dt
          Vty.KChar '/' -> openDetailSearch dt
          Vty.KChar 'n' -> detailJump dt 1
          Vty.KChar 'N' -> detailJump dt (-1)
          Vty.KChar 'j' -> vScrollBy dvp 1
          Vty.KChar 'k' -> vScrollBy dvp (-1)
          Vty.KDown -> vScrollBy dvp 1
          Vty.KUp -> vScrollBy dvp (-1)
          Vty.KPageDown -> vScrollBy dvp pageStep
          Vty.KPageUp -> vScrollBy dvp (negate pageStep)
          Vty.KChar 'd' | Vty.MCtrl `elem` mods -> vScrollBy dvp (pageStep `div` 2)
          Vty.KChar 'u' | Vty.MCtrl `elem` mods -> vScrollBy dvp (negate (pageStep `div` 2))
          Vty.KChar 'g' -> vScrollToBeginning dvp
          Vty.KHome -> vScrollToBeginning dvp
          Vty.KChar 'G' -> vScrollToEnd dvp
          Vty.KEnd -> vScrollToEnd dvp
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
      Vty.KEnter -> enterOrDrill -- 有子資源則鑽入，否則開 JSON
      Vty.KChar 'i' -> enterDetail -- info：一律開 JSON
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
    dvp = viewportScroll DetailVP
    pageStep = 20 :: Int
handleNormal _ = pure ()

tryAction :: Text -> L.List Name Row -> Char -> EventM Name St ()
tryAction vid l c = do
  st <- get
  case findView st vid of
    Just rv
      | not (gcReadOnly (stCtx st))
      , Just act <- lookup c [(actKey a, a) | a <- rvActions rv]
      , Just (_, row) <- L.listSelectedElement l ->
          if actDanger act
            then pushScreen (ScrConfirm vid act row)
            else runActionNow vid act row
    _ -> pure ()

-- | Enter：目前 view 有 rvDrill 則鑽入子資源，否則等同 i（開 JSON）。
enterOrDrill :: EventM Name St ()
enterOrDrill = do
  st <- get
  case topScreen st of
    ScrTable vid l _
      | Just (_, row) <- L.listSelectedElement l ->
          case findView st vid >>= rvDrill of
            Just d -> drill d row
            Nothing -> openDetail vid row
    _ -> pure ()

-- | i：開啟目前選取列的 JSON detail。
enterDetail :: EventM Name St ()
enterDetail = do
  scr <- gets topScreen
  case scr of
    ScrTable vid l _
      | Just (_, row) <- L.listSelectedElement l -> openDetail vid row
    _ -> pure ()

-- | 開啟 Detail：先顯示列表快取的 JSON，背景呼叫 rvDescribe 補完整資料。
openDetail :: Text -> Row -> EventM Name St ()
openDetail vid row = do
  pushScreen (ScrDetail (newDetail vid row (rowRaw row)))
  startDescribe vid row

-- | 鑽入子資源：建構子 view、註冊、推入新表格畫面（保留快取）。
drill :: Drill -> Row -> EventM Name St ()
drill d row = do
  st0 <- get
  let child = drillInto d row
      cid = rvId child
      cached = maybe [] vdRows (Map.lookup cid (stData st0))
  modify $ \st ->
    st
      { stDrilled = Map.insert cid child (stDrilled st)
      , stData = Map.insertWith (\_ old -> old) cid emptyViewData (stData st)
      , stScreens = ScrTable cid (mkList "" cached) "" : stScreens st
      }
  startFetch cid

-- Detail 頁內搜尋與捲動 --------------------------------------------------------

-- | 某 view 的 Detail 置頂欄位（決定樹狀行順序，須與渲染一致）。
detailPinned :: St -> Text -> [Text]
detailPinned st vid =
  maybe [] dsPinned (findView st vid >>= rvDetailSchema)

clampCursor :: [Int] -> Int -> Int
clampCursor ms c = if null ms then 0 else max 0 (min c (length ms - 1))

-- | 切換樹狀/原始 JSON；行數改變，依現有搜尋字串重算命中。
toggleDetailRaw :: DetailState -> EventM Name St ()
toggleDetailRaw dt = do
  st <- get
  let raw' = not (dtRaw dt)
      ls = displayLines raw' (detailPinned st (dtVid dt)) (dtContent dt)
      ms = matchLines (dtQuery dt) ls
  modify (replaceTop (ScrDetail dt {dtRaw = raw', dtMatches = ms, dtCursor = clampCursor ms (dtCursor dt)}))

-- | 開啟搜尋輸入列（預填目前 query）。
openDetailSearch :: DetailState -> EventM Name St ()
openDetailSearch dt =
  modify (replaceTop (ScrDetail dt {dtSearchEd = Just (mkEditor DetailSearchEd (dtQuery dt))}))

-- | 搜尋輸入列的按鍵處理。
handleDetailSearch :: DetailState -> E.Editor Text Name -> Vty.Key -> [Vty.Modifier] -> EventM Name St ()
handleDetailSearch dt ed key mods = case key of
  Vty.KEsc -> modify (replaceTop (ScrDetail dt {dtSearchEd = Nothing})) -- 取消輸入，保留原 query
  Vty.KChar 'u'
    | Vty.MCtrl `elem` mods -> -- 一鍵清空搜尋輸入
        modify (replaceTop (ScrDetail dt {dtSearchEd = Just (mkEditor DetailSearchEd "")}))
  Vty.KEnter -> do
    let q = T.strip (T.concat (E.getEditContents ed))
    st <- get
    let ls = displayLines (dtRaw dt) (detailPinned st (dtVid dt)) (dtContent dt)
        ms = matchLines q ls
        dt' = dt {dtSearchEd = Nothing, dtQuery = q, dtMatches = ms, dtCursor = 0}
    modify (replaceTop (ScrDetail dt'))
    case ms of
      [] -> when (not (T.null q)) (setMsg True ("找不到：" <> q))
      (ln : _) -> do
        setMsg False (matchStatus dt')
        scrollToLine ln
  _ -> do
    (ed', _) <-
      nestEventM ed (E.handleEditorEvent (VtyEvent (Vty.EvKey key mods) :: BrickEvent Name GcpEvent))
    modify (replaceTop (ScrDetail dt {dtSearchEd = Just ed'}))

-- | 跳到下一個（dir=1）/ 上一個（dir=-1）命中，循環。
detailJump :: DetailState -> Int -> EventM Name St ()
detailJump dt dir
  | null (dtMatches dt) =
      when (not (T.null (dtQuery dt))) (setMsg True ("找不到：" <> dtQuery dt))
  | otherwise = do
      let n = length (dtMatches dt)
          cur = (dtCursor dt + dir) `mod` n
          dt' = dt {dtCursor = cur}
      modify (replaceTop (ScrDetail dt'))
      setMsg False (matchStatus dt')
      scrollToLine (dtMatches dt' !! cur)

matchStatus :: DetailState -> Text
matchStatus dt =
  "符合「"
    <> dtQuery dt
    <> "」 "
    <> tshow (dtCursor dt + 1)
    <> "/"
    <> tshow (length (dtMatches dt))
    <> "（n:下一個  N:上一個  Esc:清除）"

-- | 絕對捲動到某行（每行高度皆 1）；讓命中留在頂端下方 3 行處。
scrollToLine :: Int -> EventM Name St ()
scrollToLine ln = do
  let vp = viewportScroll DetailVP
  vScrollToBeginning vp
  vScrollBy vp (max 0 (ln - 3))

-- | 建立單行編輯器並把游標移到結尾（供補全/預填）。
mkEditor :: Name -> Text -> E.Editor Text Name
mkEditor n t = E.applyEdit gotoEOF (E.editorText n (Just 1) t)

-- | 背景抓取單一資源的完整 JSON（rvDescribe）。
startDescribe :: Text -> Row -> EventM Name St ()
startDescribe vid row = do
  st <- get
  case findView st vid of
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
      Vty.KChar 'u'
        | Vty.MCtrl `elem` mods -> updateQuery qs {qsEditor = mkEditor QueryEd ""} -- 一鍵清空
      _ -> do
        (ed', _) <-
          nestEventM
            (qsEditor qs)
            (E.handleEditorEvent (VtyEvent (Vty.EvKey key mods) :: BrickEvent Name GcpEvent))
        updateQuery qs {qsEditor = ed'}
  | otherwise = case key of
      Vty.KEsc -> popScreen
      Vty.KChar 'q' -> halt
      Vty.KChar 'e' -> updateQuery qs {qsFocusInput = True} -- 編輯查詢
      Vty.KChar '/' -> updateQuery qs {qsFocusInput = True}
      Vty.KChar 'r' -> case qsLastQuery qs of
        Just q -> runQuery qv qs q
        Nothing -> updateQuery qs {qsFocusInput = True}
      Vty.KEnter -> openQueryDetail
      Vty.KChar 'i' -> openQueryDetail -- info：開 JSON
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
    openQueryDetail = case L.listSelectedElement (qsList qs) of
      Just (_, row) -> pushScreen (ScrDetail (newDetail (qvId qv) row (rowRaw row)))
      Nothing -> pure ()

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
  Vty.EvKey (Vty.KChar 'u') [Vty.MCtrl] -> -- 一鍵清空
    modify (\st -> st {stMode = MPalette (mkEditor PaletteEd "")})
  Vty.EvKey (Vty.KChar '\t') [] -> do -- Tab 自動補全
    st <- get
    let inp = T.concat (E.getEditContents ed)
        new = case paletteCandidates st inp of
          [] -> inp
          [only] -> only -- 唯一 → 補滿
          cands ->
            let lcp = commonPrefix cands -- 多個 → 補到共同前綴
             in if T.length lcp > T.length inp then lcp else inp
    modify (\s -> s {stMode = MPalette (mkEditor PaletteEd new)})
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
  Vty.EvKey (Vty.KChar 'u') [Vty.MCtrl] -> do -- 一鍵清空過濾
    modify (\st -> st {stMode = MFilter (mkEditor FilterEd "")})
    setTableFilter ""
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
