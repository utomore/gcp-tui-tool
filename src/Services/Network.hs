-- | 網路（VPC）家族模組：networks、subnets、firewalls、routers、Cloud NAT。
--
-- 設計：這些都屬 compute API，且維運上多以「跨全網瀏覽」為主（k9s 風格），
-- 因此各自為獨立的頂層 view（各有 palette 別名），而非全部塞進單一 view 再靠巢狀導覽。
-- 巢狀（rvDrill）只用在親子關係強、子資源脫離親資源就沒意義的情境：
--   networks → 該網路的 subnets（server-side filter）、routers → 該 router 的 nats。
-- Cloud NAT 無獨立 list API，於 routers 的 nats[] 攤平呈現。
module Services.Network
  ( networkModule
  , parseNetworks
  , parseSubnets
  , parseFirewalls
  , parseRouters
  , parseNats
  , fmtRules
  ) where

import Data.Aeson (Value)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Core.Http (getPaginated)
import Core.Json (aggregated, jArray, jBool, jNum, jText, lastSeg, parseTime, tshow)
import Core.Types

networkModule :: ServiceModule
networkModule =
  ServiceModule
    { smId = "network"
    , smTitle = "VPC Network"
    , smViews = [networksView, subnetsView, firewallsView, routersView, natView]
    , smQueryViews = []
    , smApis = ["compute.googleapis.com"]
    }

computeBase :: Text -> Text
computeBase proj = "https://compute.googleapis.com/compute/v1/projects/" <> proj

-- Networks --------------------------------------------------------------------

networksView :: ResourceView
networksView =
  ResourceView
    { rvId = "network.networks"
    , rvTitle = "VPC Networks"
    , rvAliases = ["network", "networks", "vpc", "vpcs"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "MODE" (Fixed 8)
        , Column "ROUTING" (Fixed 9)
        , Column "SUBNETS" (Fixed 8)
        , Column "MTU" (Fixed 6)
        , Column "AGE" (Fixed 6)
        ]
    , rvFetch = \ctx -> do
        pages <- getPaginated ctx (computeBase (gcProject ctx) <> "/global/networks?maxResults=200")
        pure (parseNetworks <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "autoCreateSubnetworks", "routingConfig", "mtu", "subnetworks", "peerings"])
    , rvDrill = Just (Drill "subnets" subnetsForNetwork)
    }

parseNetworks :: [Value] -> [Row]
parseNetworks = concatMap (maybe [] (mapMaybe netRow) . jArray ["items"])
  where
    netRow v = do
      name <- jText ["name"] v
      let mode = if jBool ["autoCreateSubnetworks"] v == Just True then "AUTO" else "CUSTOM"
          routing = fromMaybe "-" (jText ["routingConfig", "routingMode"] v)
          nsub = maybe 0 length (jArray ["subnetworks"] v)
          mtu = maybe "-" tshow (jNum ["mtu"] v >>= \n -> Just (round n :: Integer))
          age = maybe (CellText "-") CellTime (jText ["creationTimestamp"] v >>= parseTime)
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText mode
              , CellText routing
              , CellText (tshow nsub)
              , CellText mtu
              , age
              ]
          , rowRaw = v
          }

-- Subnets（跨區彙整；也可由 network 鑽入）-------------------------------------

subnetsView :: ResourceView
subnetsView =
  ResourceView
    { rvId = "network.subnets"
    , rvTitle = "Subnets"
    , rvAliases = ["subnet", "subnets", "subnetworks"]
    , rvColumns = subnetColumns
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            (computeBase (gcProject ctx) <> "/aggregated/subnetworks?maxResults=500&returnPartialSuccess=true")
        pure (parseSubnets <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema = subnetSchema
    , rvDrill = Nothing
    }

subnetColumns :: [Column]
subnetColumns =
  [ Column "NAME" Expand
  , Column "REGION" (Fixed 16)
  , Column "NETWORK" (Fixed 18)
  , Column "CIDR" (Fixed 20)
  , Column "GATEWAY" (Fixed 15)
  , Column "PGA" (Fixed 5)
  ]

subnetSchema :: Maybe DetailSchema
subnetSchema =
  Just (DetailSchema ["name", "network", "ipCidrRange", "region", "gatewayAddress", "secondaryIpRanges", "privateIpGoogleAccess"])

-- | 由 network 鑽入：以 server-side filter 只取該網路的 subnets。
subnetsForNetwork :: Row -> ResourceView
subnetsForNetwork net =
  ResourceView
    { rvId = "network.subnets@" <> netName
    , rvTitle = "Subnets · " <> netName
    , rvAliases = []
    , rvColumns = subnetColumns
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( computeBase (gcProject ctx)
                <> "/aggregated/subnetworks?maxResults=500&returnPartialSuccess=true"
                <> "&filter=network=\""
                <> selfLink
                <> "\""
            )
        pure (parseSubnets <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema = subnetSchema
    , rvDrill = Nothing
    }
  where
    netName = fromMaybe "?" (jText ["name"] (rowRaw net))
    selfLink = fromMaybe "" (jText ["selfLink"] (rowRaw net))

parseSubnets :: [Value] -> [Row]
parseSubnets = concatMap (mapMaybe (subRow . snd) . aggregated "subnetworks")
  where
    subRow v = do
      name <- jText ["name"] v
      let region = maybe "-" lastSeg (jText ["region"] v)
          network = maybe "-" lastSeg (jText ["network"] v)
          cidr = fromMaybe "-" (jText ["ipCidrRange"] v)
          gw = fromMaybe "-" (jText ["gatewayAddress"] v)
          pga = if jBool ["privateIpGoogleAccess"] v == Just True then "on" else "off"
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText region
              , CellText network
              , CellText cidr
              , CellText gw
              , CellText pga
              ]
          , rowRaw = v
          }

-- Firewalls -------------------------------------------------------------------

firewallsView :: ResourceView
firewallsView =
  ResourceView
    { rvId = "network.firewalls"
    , rvTitle = "Firewall Rules"
    , rvAliases = ["firewall", "firewalls", "fw"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "NETWORK" (Fixed 14)
        , Column "DIR" (Fixed 8)
        , Column "PRIO" (Fixed 6)
        , Column "ACTION" (Fixed 9)
        , Column "RULES" (Fixed 22)
        ]
    , rvFetch = \ctx -> do
        pages <- getPaginated ctx (computeBase (gcProject ctx) <> "/global/firewalls?maxResults=300")
        pure (parseFirewalls <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "network", "direction", "priority", "allowed", "denied", "sourceRanges", "targetTags", "disabled"])
    , rvDrill = Nothing
    }

parseFirewalls :: [Value] -> [Row]
parseFirewalls = concatMap (maybe [] (mapMaybe fwRow) . jArray ["items"])
  where
    fwRow v = do
      name <- jText ["name"] v
      let network = maybe "-" lastSeg (jText ["network"] v)
          dir = fromMaybe "INGRESS" (jText ["direction"] v)
          prio = maybe "-" (tshow . (round :: Double -> Integer)) (jNum ["priority"] v)
          disabled = jBool ["disabled"] v == Just True
          allowed = jArray ["allowed"] v
          denied = jArray ["denied"] v
          (act, rules)
            | disabled = (CellStatus StWarn "DISABLED", fmtRules (fromMaybe [] (allowed <> denied)))
            | Just a <- allowed = (CellStatus StOk "ALLOW", fmtRules a)
            | Just d <- denied = (CellStatus StErr "DENY", fmtRules d)
            | otherwise = (CellText "-", "-")
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText network
              , CellText dir
              , CellText prio
              , act
              , CellText rules
              ]
          , rowRaw = v
          }

-- | 把 allowed/denied 規則濃縮成一格："tcp:22,80;udp:53"、"all"。
fmtRules :: [Value] -> Text
fmtRules [] = "-"
fmtRules rs = T.intercalate ";" (map one rs)
  where
    one r =
      let proto = fromMaybe "?" (jText ["IPProtocol"] r)
          ports = fromMaybe [] (jArray ["ports"] r)
          ptxt = T.intercalate "," (mapMaybe (jText []) ports)
       in if T.null ptxt then proto else proto <> ":" <> ptxt

-- Routers ---------------------------------------------------------------------

routersView :: ResourceView
routersView =
  ResourceView
    { rvId = "network.routers"
    , rvTitle = "Cloud Routers"
    , rvAliases = ["router", "routers"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "REGION" (Fixed 16)
        , Column "NETWORK" (Fixed 18)
        , Column "ASN" (Fixed 8)
        , Column "NATS" (Fixed 6)
        , Column "IFACES" (Fixed 7)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            (computeBase (gcProject ctx) <> "/aggregated/routers?maxResults=500&returnPartialSuccess=true")
        pure (parseRouters <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "network", "region", "bgp", "nats", "interfaces", "bgpPeers"])
    , rvDrill = Just (Drill "nats" natsForRouter)
    }

parseRouters :: [Value] -> [Row]
parseRouters = concatMap (mapMaybe (routerRow . snd) . aggregated "routers")
  where
    routerRow v = do
      name <- jText ["name"] v
      let region = maybe "-" lastSeg (jText ["region"] v)
          network = maybe "-" lastSeg (jText ["network"] v)
          asn = maybe "-" (tshow . (round :: Double -> Integer)) (jNum ["bgp", "asn"] v)
          nnat = maybe 0 length (jArray ["nats"] v)
          niface = maybe 0 length (jArray ["interfaces"] v)
      pure
        Row
          { rowKey = fromMaybe name (jText ["selfLink"] v)
          , rowCells =
              [ CellText name
              , CellText region
              , CellText network
              , CellText asn
              , CellText (tshow nnat)
              , CellText (tshow niface)
              ]
          , rowRaw = v
          }

-- Cloud NAT（攤平 routers 的 nats[]）------------------------------------------

natView :: ResourceView
natView =
  ResourceView
    { rvId = "network.nat"
    , rvTitle = "Cloud NAT"
    , rvAliases = ["nat", "nats", "cloudnat"]
    , rvColumns = natColumns
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            (computeBase (gcProject ctx) <> "/aggregated/routers?maxResults=500&returnPartialSuccess=true")
        pure (parseNats <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema = natSchema
    , rvDrill = Nothing
    }

natColumns :: [Column]
natColumns =
  [ Column "NAME" Expand
  , Column "ROUTER" (Fixed 18)
  , Column "REGION" (Fixed 16)
  , Column "IP ALLOC" (Fixed 12)
  , Column "SUBNET SCOPE" Expand
  ]

natSchema :: Maybe DetailSchema
natSchema =
  Just (DetailSchema ["name", "natIpAllocateOption", "sourceSubnetworkIpRangesToNat", "natIps", "subnetworks"])

-- | 把每個 router 的 nats[] 攤平成獨立列（NAT 無獨立 list API）。
parseNats :: [Value] -> [Row]
parseNats = concatMap (concatMap routerNats . map snd . aggregated "routers")
  where
    routerNats router =
      let rname = fromMaybe "-" (jText ["name"] router)
          region = maybe "-" lastSeg (jText ["region"] router)
       in mapMaybe (natRow rname region) (fromMaybe [] (jArray ["nats"] router))
    natRow rname region v = do
      name <- jText ["name"] v
      let alloc = fromMaybe "-" (jText ["natIpAllocateOption"] v)
          scope = fromMaybe "-" (jText ["sourceSubnetworkIpRangesToNat"] v)
      pure
        Row
          { rowKey = rname <> "/" <> name
          , rowCells =
              [ CellText name
              , CellText rname
              , CellText region
              , CellText alloc
              , CellText scope
              ]
          , rowRaw = v
          }

-- | 由 router 鑽入其 nats（單一 router 的 nats[]）。
natsForRouter :: Row -> ResourceView
natsForRouter router =
  ResourceView
    { rvId = "network.nat@" <> rname
    , rvTitle = "Cloud NAT · " <> rname
    , rvAliases = []
    , rvColumns = natColumns
    , rvFetch = \_ -> pure (Right (mapMaybe natRow (fromMaybe [] (jArray ["nats"] (rowRaw router)))))
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema = natSchema
    , rvDrill = Nothing
    }
  where
    rname = fromMaybe "?" (jText ["name"] (rowRaw router))
    region = maybe "-" lastSeg (jText ["region"] (rowRaw router))
    natRow v = do
      name <- jText ["name"] v
      let alloc = fromMaybe "-" (jText ["natIpAllocateOption"] v)
          scope = fromMaybe "-" (jText ["sourceSubnetworkIpRangesToNat"] v)
      pure
        Row
          { rowKey = rname <> "/" <> name
          , rowCells =
              [ CellText name
              , CellText rname
              , CellText region
              , CellText alloc
              , CellText scope
              ]
          , rowRaw = v
          }
