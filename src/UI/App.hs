-- | brick App 組裝與啟動。
module UI.App
  ( runApp
  ) where

import Brick (App (..), customMain, getVtyHandle, showFirstCursor)
import Brick.BChan (newBChan, writeBChan)
import Control.Concurrent (forkIO)
import Control.Monad (forever, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Class (get)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Graphics.Vty qualified as Vty
import Graphics.Vty.CrossPlatform (mkVty)
import System.Exit (die)

import Data.Word (Word32)

import Core.Registry (Index (..), buildIndex)
import Core.Types (GcpContext)
import UI.Events (handleEvent, startFetch)
import UI.State
import UI.Theme (theMap)
import UI.Views (drawUI)

-- | C 層的 sleep：不經 GHC timer manager。
-- GHC 9.14.1 + vty 在 macOS 上偶發 timer manager 凍結（threadDelay 永不醒來），
-- 心跳執行緒必須繞過它，watchdog 才能在凍結時仍然運作。
foreign import ccall safe "unistd.h sleep" c_sleep :: Word32 -> IO Word32

theApp :: App St GcpEvent Name
theApp =
  App
    { appDraw = drawUI
    , appChooseCursor = showFirstCursor
    , appHandleEvent = handleEvent
    , appStartEvent = startEvent
    , appAttrMap = const theMap
    }
  where
    startEvent = do
      -- 開啟滑鼠支援（終端支援才開）
      vty <- getVtyHandle
      let out = Vty.outputIface vty
      when (Vty.supportsMode out Vty.Mouse) $
        liftIO (Vty.setMode out Vty.Mouse True)
      st <- get
      mapM_ startFetch (screenViewId (topScreen st))

defaultViewId :: T.Text
defaultViewId = "compute.instances"

runApp :: GcpContext -> IO ()
runApp ctx = case buildIndex of
  Left err -> die (T.unpack err)
  Right ix -> do
    vid <-
      if Map.member defaultViewId (ixViews ix)
        then pure defaultViewId
        else case Map.keys (ixViews ix) of
          (v : _) -> pure v
          [] -> die "Registry 中沒有任何 view"
    chan <- newBChan 64
    now <- getCurrentTime
    let st0 =
          St
            { stCtx = ctx
            , stChan = chan
            , stViews = ixViews ix
            , stDrilled = Map.empty
            , stQueries = ixQueries ix
            , stAliases = ixAliases ix
            , stScreens = [ScrTable vid (mkList "" []) ""]
            , stData = Map.singleton vid emptyViewData
            , stInFlight = Map.empty
            , stGen = Map.empty
            , stMode = MNormal
            , stMsg = Nothing
            , stProjects = PLUnloaded
            , stNow = now
            }
    -- 秒級心跳：驅動輪詢、相對時間與 watchdog。
    -- 刻意用 c_sleep 而非 threadDelay（見上方 FFI 註解）。
    _ <- forkIO . forever $ do
      _ <- c_sleep 2
      t <- getCurrentTime
      writeBChan chan (Tick t)
    let buildVty = mkVty Vty.defaultConfig
    initialVty <- buildVty
    void (customMain initialVty buildVty (Just chan) theApp st0)
