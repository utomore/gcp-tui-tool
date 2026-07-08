-- | 負載平衡模組（compute API）：forwarding rules（前端）與 backend services（後端）。
-- GCP 的「LB」由多個資源組成；最貼近使用者「一個 LB」心智的是 forwarding rule（前端進入點），
-- 因此列為主要 view，backend services 為次要 view。scope（region / global）由 aggregated 鍵推導。
module Services.LoadBalancing
  ( loadBalancingModule
  , parseForwardingRules
  , parseBackendServices
  , parseHttpsProxies
  , parseHttpProxies
  ) where

import Data.Aeson (Value)
import Data.Aeson.Key (Key)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Core.Http (getPaginated)
import Core.Json (aggregated, jArray, jText, lastSeg, tshow)
import Core.Types

loadBalancingModule :: ServiceModule
loadBalancingModule =
  ServiceModule
    { smId = "lb"
    , smTitle = "Load Balancing"
    , smViews = [forwardingRulesView, targetProxiesView, backendServicesView]
    , smQueryViews = []
    , smApis = ["compute.googleapis.com"]
    }

computeBase :: Text -> Text
computeBase proj = "https://compute.googleapis.com/compute/v1/projects/" <> proj

-- Forwarding rules（前端）------------------------------------------------------

forwardingRulesView :: ResourceView
forwardingRulesView =
  ResourceView
    { rvId = "lb.forwardingRules"
    , rvTitle = "Load Balancers (Forwarding Rules)"
    , rvAliases = ["lb", "forwarding", "forwardingrules", "fr"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "SCOPE" (Fixed 14)
        , Column "SCHEME" (Fixed 18)
        , Column "IP" (Fixed 16)
        , Column "PORTS" (Fixed 12)
        , Column "TARGET" Expand
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            (computeBase (gcProject ctx) <> "/aggregated/forwardingRules?maxResults=500&returnPartialSuccess=true")
        pure (parseForwardingRules <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "loadBalancingScheme", "IPAddress", "IPProtocol", "portRange", "target", "backendService"])
    , rvDrill = Nothing
    }

parseForwardingRules :: [Value] -> [Row]
parseForwardingRules = concatMap (mapMaybe frRow . aggregated "forwardingRules")
  where
    frRow (scopeKey, v) = do
      name <- jText ["name"] v
      let scope = lastSeg scopeKey -- "us-central1" 或 "global"
          scheme = fromMaybe "-" (jText ["loadBalancingScheme"] v)
          ip = fromMaybe "-" (jText ["IPAddress"] v)
          proto = fromMaybe "" (jText ["IPProtocol"] v)
          ports = portsOf v
          portTxt = if T.null ports then proto else proto <> " " <> ports
          target =
            fromMaybe "-" $
              (lastSeg <$> jText ["target"] v)
                `orElse` (lastSeg <$> jText ["backendService"] v)
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText scope
              , CellText scheme
              , CellText ip
              , CellText portTxt
              , CellText target
              ]
          , rowRaw = v
          }
    portsOf v =
      fromMaybe "" $
        jText ["portRange"] v
          `orElse` (T.intercalate "," . mapMaybe (jText []) <$> jArray ["ports"] v)

-- Target proxies（HTTPS / HTTP 前端代理）--------------------------------------

targetProxiesView :: ResourceView
targetProxiesView =
  ResourceView
    { rvId = "lb.targetProxies"
    , rvTitle = "Target Proxies (HTTPS/HTTP)"
    , rvAliases = ["targetproxies", "proxies", "tp", "httpsproxy"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "SCOPE" (Fixed 12)
        , Column "TYPE" (Fixed 6)
        , Column "URL MAP" (Fixed 24)
        , Column "SSL" (Fixed 5)
        , Column "QUIC" (Fixed 8)
        ]
    , rvFetch = \ctx -> do
        let base = computeBase (gcProject ctx)
        hs <- getPaginated ctx (base <> "/aggregated/targetHttpsProxies?maxResults=500&returnPartialSuccess=true")
        ht <- getPaginated ctx (base <> "/aggregated/targetHttpProxies?maxResults=500&returnPartialSuccess=true")
        pure $ case (hs, ht) of
          (Left e, Left _) -> Left e -- 兩者皆失敗才報錯
          _ -> Right (either (const []) parseHttpsProxies hs <> either (const []) parseHttpProxies ht)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "urlMap", "sslCertificates", "sslPolicy", "quicOverride"])
    , rvDrill = Nothing
    }

parseHttpsProxies :: [Value] -> [Row]
parseHttpsProxies = parseProxies True "targetHttpsProxies"

parseHttpProxies :: [Value] -> [Row]
parseHttpProxies = parseProxies False "targetHttpProxies"

-- | 解析 target proxies；HTTPS 標綠（加密）、HTTP 標黃（未加密）以利一眼辨識。
parseProxies :: Bool -> Key -> [Value] -> [Row]
parseProxies isHttps aggKey = concatMap (mapMaybe proxyRow . aggregated aggKey)
  where
    proxyRow (scopeKey, v) = do
      name <- jText ["name"] v
      let scope = lastSeg scopeKey
          urlMap = maybe "-" lastSeg (jText ["urlMap"] v)
          typ = if isHttps then CellStatus StOk "HTTPS" else CellStatus StWarn "HTTP"
          ssl =
            if isHttps
              then CellText (tshow (maybe 0 length (jArray ["sslCertificates"] v)))
              else CellText "-"
          quic = if isHttps then fromMaybe "-" (jText ["quicOverride"] v) else "-"
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText scope
              , typ
              , CellText urlMap
              , ssl
              , CellText quic
              ]
          , rowRaw = v
          }

-- Backend services（後端）-----------------------------------------------------

backendServicesView :: ResourceView
backendServicesView =
  ResourceView
    { rvId = "lb.backendServices"
    , rvTitle = "Backend Services"
    , rvAliases = ["backends", "backendservices", "bs"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "SCOPE" (Fixed 14)
        , Column "PROTO" (Fixed 8)
        , Column "SCHEME" (Fixed 18)
        , Column "BACKENDS" (Fixed 9)
        , Column "HC" (Fixed 4)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            (computeBase (gcProject ctx) <> "/aggregated/backendServices?maxResults=500&returnPartialSuccess=true")
        pure (parseBackendServices <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "protocol", "loadBalancingScheme", "backends", "healthChecks", "sessionAffinity"])
    , rvDrill = Nothing
    }

parseBackendServices :: [Value] -> [Row]
parseBackendServices = concatMap (mapMaybe bsRow . aggregated "backendServices")
  where
    bsRow (scopeKey, v) = do
      name <- jText ["name"] v
      let scope = lastSeg scopeKey
          proto = fromMaybe "-" (jText ["protocol"] v)
          scheme = fromMaybe "-" (jText ["loadBalancingScheme"] v)
          nback = maybe 0 length (jArray ["backends"] v)
          nhc = maybe 0 length (jArray ["healthChecks"] v)
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText scope
              , CellText proto
              , CellText scheme
              , CellText (tshow nback)
              , CellText (tshow nhc)
              ]
          , rowRaw = v
          }

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y
