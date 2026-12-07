module WebDriverPreCore.Extended.HTTP.Locate
  ( ExtendedRoleLocateSingleton (..),
    LocateOpts (..),
    LocateActions (..),
    SingletonCardinality (..),
    WDTrace (..),
    LocateException (..),
    locate,
    locateFromElement,
    locateAll,
    locateAllFromElement,
    locateFromShadowElement,
    locateAllFromShadowElement,
  )
where

import Control.Exception (Exception)
import Control.Monad (foldM, join)
import Data.Aeson as A (FromJSON, Result (..), ToJSON, Value, fromJSON, toJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as LST
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (catMaybes)
import Data.Text
import Data.Text qualified as T
import GHC.Generics (Generic)
import GHC.Stack (HasCallStack)
import WebDriverPreCore.Extended.Common.Locatable (Locatable (..), ShadowLocatable (..), ShadowLocatableParam (..))
import WebDriverPreCore.Extended.Common.Locate
  ( CompoundLocator,
    DisplayedCheck (..),
    HttpLoc (..),
    LeafCardinality (..),
    LocateException (..),
    Locator,
    PartialLocateException,
    RoleLocator (..),
    SingletonCardinality (..),
    addLocToException,
    displayedJS,
    filterDisplayed,
    filterDisplayedForSingleton,
    shouldRunDisplayedCheck,
    xPathRelativePrefix,
  )
import WebDriverPreCore.Extended.Common.Locate qualified as LI
import WebDriverPreCore.HTTP.Protocol as HTTPP (ElementId, Script (..), Selector (..), ShadowRootElementId, WebDriverException)
import WebDriverPreCore.Utils.Utils (bindRight, bindRight', txt)
import Prelude as P hiding (log)

data ExtendedRoleLocateSingleton = ExtLocateNever | ExtLocateSingletonMiss | ExtLocateAlways deriving (Show, Eq)

data RoleJSSecondPass = DoRoleJSSecondPass | NoRoleJSSecondPass deriving (Show, Eq)

data WDTrace
  = Prepared
      { loc :: Locator,
        reducedLoc :: CompoundLocator HttpLoc
      }
  | PrepareFailed
      { loc :: Locator,
        error :: LocateException
      }
  | JSDisplayedCheck
      { beforeCheck :: [ElementId],
        afterCheck :: [ElementId]
      }
  | LeafLocate
      { selector :: Selector,
        cardinality :: LeafCardinality,
        found :: [ElementId]
      }
  | RoleSecondPassLabeledBy
      { role :: RoleLocator,
        elms :: [ElementId]
      }
  | RoleSecondPassFor
      { role :: RoleLocator,
        elms :: [ElementId]
      }
  deriving (Show, Eq, Generic)

instance ToJSON WDTrace

instance FromJSON WDTrace

-- | Options for singleton locate functions ('locateHttp', 'locateFromElementHttp').
data LocateOpts = MkLocateOpts
  { jsRecheckDisplayed :: DisplayedCheck,
    extendedRoleLocation :: ExtendedRoleLocateSingleton,
    singletonCardinality :: SingletonCardinality,
    mkDefaultLoc :: Text -> Locator
  }

-- | Actions for singleton locate functions ('locateHttp', 'locateFirstHttp', 'locateFromElementHttp').
data LocateActions m = MkLocateActions
  { catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: WDTrace -> m (),
    findElement :: Selector -> m ElementId,
    findElementFromElement :: ElementId -> Selector -> m ElementId,
    findElements :: Selector -> m [ElementId],
    findElementsFromElement :: ElementId -> Selector -> m [ElementId],
    executeScript :: Script -> m Value,
    getElementAttribute :: ElementId -> Text -> m (Maybe Text),
    getElementText :: ElementId -> m Text,
    getElementShadowRoot :: ElementId -> m ShadowRootElementId,
    findElementFromShadowRoot :: ShadowRootElementId -> Selector -> m ElementId,
    findElementsFromShadowRoot :: ShadowRootElementId -> Selector -> m [ElementId]
  }

data LocParams m = MkLocParams
  { catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: WDTrace -> m (),
    findElement :: Selector -> m ElementId,
    findElementFromElement :: ElementId -> Selector -> m ElementId,
    findElements :: Selector -> m [ElementId],
    findElementsFromElement :: ElementId -> Selector -> m [ElementId],
    executeScript :: Script -> m Value,
    getElementAttribute :: ElementId -> Text -> m (Maybe Text),
    getElementText :: ElementId -> m Text,
    defaultLoc :: Text -> Locator,
    getElementShadowRoot :: ElementId -> m ShadowRootElementId,
    findElementFromShadowRoot :: ShadowRootElementId -> Selector -> m ElementId,
    findElementsFromShadowRoot :: ShadowRootElementId -> Selector -> m [ElementId],
    jsRecheckDisplayed :: DisplayedCheck,
    extendedRoleLocation :: ExtendedRoleLocateSingleton,
    singletonCardinality :: SingletonCardinality
  }

mkParams :: LocateOpts -> LocateActions m -> LocParams m
mkParams MkLocateOpts {mkDefaultLoc = defaultLoc, ..} MkLocateActions {..} = MkLocParams {..}

-- | Extract a single element from a locate result.
mkSingleton :: Locator -> Either LocateException [ElementId] -> Either LocateException ElementId
mkSingleton loc = \case
  Right (x : _) -> Right x
  Right [] -> Left $ addLocToException loc elementNotFoundError
  Left e -> Left e

-- | Locate a unique or first-matching element from the document root.
locate :: forall m. (Monad m) => LocateActions m -> LocateOpts -> Locator -> m (Either LocateException ElementId)
locate actions opts l = mkSingleton l <$> runHttpAction actions opts Nothing httpLocateSingleton l

-- | Locate all matching elements from the document root.
locateAll :: forall m. (Monad m) => LocateActions m -> LocateOpts -> Locator -> m (Either LocateException [ElementId])
locateAll actions opts = runHttpAction actions opts Nothing httpLocateAll

-- TODO - DOCUMENTATION
-- TODO: working with shadow root docs
-- BiDI
-- Http

-- | Locate a unique or first-matching element rooted at a given element.
locateFromElement :: forall m rootLoc. (Monad m, Locatable rootLoc ElementId) => LocateActions m -> LocateOpts -> rootLoc -> Locator -> m (Either LocateException ElementId)
locateFromElement actions opts rootIdOrLocator l =
  applyLocate opts.mkDefaultLoc (locate actions opts) rootIdOrLocator
    >>= bindRight
      \rootId -> mkSingleton l <$> runHttpAction actions opts (Just $ Document rootId) httpLocateSingleton l

-- | Locate all matching elements rooted at a given element.
locateAllFromElement :: forall m rootLoc. (Monad m, Locatable rootLoc ElementId) => LocateActions m -> LocateOpts -> rootLoc -> Locator -> m (Either LocateException [ElementId])
locateAllFromElement actions opts rootIdOrLocator l =
  applyLocate opts.mkDefaultLoc (locate actions opts) rootIdOrLocator
    >>= bindRight
      \rootId -> runHttpAction actions opts (Just $ Document rootId) httpLocateAll l


-- -- | Convert a ShadowLocatableParam to a ShadowRootElementId.
-- shadowLocatableToRootId :: forall m. (Monad m) => Locator -> LocateActions m -> LocateOpts -> ShadowLocatableParam -> m (Either LocateException ShadowRootElementId)
-- shadowLocatableToRootId targetLoc acts@MkLocateActions {getElementShadowRoot, catch} opts =
--   \case
--     ShadowRootElementId rootId -> pure $ Right rootId
--     ElementId elmId -> getShadowRoot elmId
--     Locator loc ->
--       locate acts opts loc
--         >>= bindRight getShadowRoot
--   where
--     getShadowRoot :: ElementId -> m (Either LocateException ShadowRootElementId)
--     getShadowRoot elmId =
--       catch
--         (Right <$> getElementShadowRoot elmId)
--         (pure . Left . flip DriverException targetLoc)

-- -- | Locate a unique or first-matching element rooted at a given element.
-- locateFromShadowElement :: forall m r. (Monad m, ShadowLocatable r) => LocateActions m -> LocateOpts -> r -> Locator -> m (Either LocateException ElementId)
-- locateFromShadowElement actions opts root l = do
--   shadowLocatableToRootId l actions opts (extractShadowLocatable root)
--     >>= bindRight
--       \rootId -> first LocateError . mkSingleton l <$> runHttpAction actions opts (Just $ Shadow rootId) httpLocateSingleton l

-- -- | Locate all matching elements rooted at a given element.
-- locateAllFromShadowElement :: forall m r. (Monad m, ShadowLocatable r) => LocateActions m -> LocateOpts -> r -> Locator -> m (Either LocateException [ElementId])
-- locateAllFromShadowElement actions opts root l =
--   do
--     shadowLocatableToRootId l actions opts (extractShadowLocatable root)
--     >>= bindRight
--       \rootId -> first LocateError <$> runHttpAction actions opts (Just $ Shadow rootId) httpLocateAll l


-- | Locate a unique or first-matching element rooted at a given element.
locateFromShadowElement :: forall m. (Monad m) => LocateActions m -> LocateOpts -> ShadowRootElementId -> Locator -> m (Either LocateException ElementId)
locateFromShadowElement actions opts rootId l = mkSingleton l <$> runHttpAction actions opts (Just $ Shadow rootId) httpLocateSingleton l

-- | Locate all matching elements rooted at a given element.
locateAllFromShadowElement :: forall m. (Monad m) => LocateActions m -> LocateOpts -> ShadowRootElementId -> Locator -> m (Either LocateException [ElementId])
locateAllFromShadowElement actions opts rootId = runHttpAction actions opts (Just $ Shadow rootId) httpLocateAll
data Root
  = Document ElementId
  | Shadow ShadowRootElementId

-- | Common implementation for all public HTTP locate functions.
-- | Common implementation for all public HTTP locate functions.
runHttpAction ::
  forall m.
  (Monad m) =>
  LocateActions m ->
  LocateOpts ->
  -- | root element
  Maybe Root ->
  (LocParams m -> CompoundLocator HttpLoc -> m (Either PartialLocateException [ElementId])) ->
  Locator ->
  m (Either LocateException [ElementId])
runHttpAction actions@MkLocateActions {catch} opts mRootId locateAction loc = do
  let p = setBaseElement mRootId $ mkParams opts actions
  case LI.transformHttp p.defaultLoc loc of
    -- log failure if transformation failed
    Left err -> do
      p.trace (PrepareFailed loc err)
      pure $ Left err
    -- run locator if transformation succeeded
    Right compoundLoc -> do
      p.trace (Prepared loc compoundLoc)
      catch
        ( catch
            (bimap (addLocToException loc) id <$> locateAction p compoundLoc)
            (pure . Left . addLocToException loc . DriverException)
        )
        (pure . Left . addLocToException loc . DriverException)
      
setBaseElement :: Maybe Root -> LocParams m -> LocParams m
setBaseElement mRootId act@MkLocParams {..} =
  maybe
    act
    ( \case
        Document eid ->
          MkLocParams
            { findElement = findElementFromElement eid,
              findElements = findElementsFromElement eid,
              ..
            }
        Shadow eid ->
          MkLocParams
            { findElement = findElementFromShadowRoot eid,
              findElements = findElementsFromShadowRoot eid,
              ..
            }
    )
    mRootId

jsFilterDisplayed ::
  forall m.
  (Monad m) =>
  LocParams m ->
  [ElementId] ->
  m [ElementId]
jsFilterDisplayed MkLocParams {trace, executeScript} elms = do
  filtered <- filterDisplayed runScript elms
  trace $
    JSDisplayedCheck
      { beforeCheck = elms,
        afterCheck = filtered
      }
  pure filtered
  where
    runScript :: [ElementId] -> m [Bool]
    runScript elms' = toBools <$> executeScript MkScript {script = displayedJS, args = [toJSON elms']}

    toBools :: Value -> [Bool]
    toBools val = case A.fromJSON val of
      A.Success bs -> bs
      A.Error _ -> error $ "library defect - jsFilterDisplayed: isDisplayed script returned unexpected value (expected [Bool]) - got:\n  " <> P.show val

-- finds leaf without display filtering
locateLeaf ::
  forall m.
  (Monad m) =>
  LocParams m ->
  RoleJSSecondPass ->
  LeafCardinality ->
  HttpLoc ->
  m [ElementId]
locateLeaf prms rolesSecondPass lc loc = do
  case loc of
    CSSHttp {} -> findElms
    XPathHttp {} -> findElms
    RoleHttp {roleSpec} ->
      case rolesSecondPass of
        NoRoleJSSecondPass -> findElms
        DoRoleJSSecondPass -> do
          sr <- findElms
          case lc of
            FindFirst ->
              case sr of
                [] -> indirectRoleElms
                x : _ -> pure [x]
            FindAll ->
              (sr <>) <$> indirectRoleElms
          where
            indirectRoleElms = findByRoleIndirect prms lc roleSpec
  where
    httpSelector :: Selector
    httpSelector = toSelector loc

    findElms :: m [ElementId]
    findElms = do
      ids <- case lc of
        FindFirst -> fmap LST.singleton $ prms.findElement httpSelector
        FindAll -> prms.findElements httpSelector
      prms.trace $ LeafLocate httpSelector lc ids
      pure ids

chkRefilterSingleton ::
  forall m.
  (Monad m) =>
  LocParams m ->
  [ElementId] ->
  m [ElementId]
chkRefilterSingleton actions =
  filterDisplayedForSingleton (jsFilterDisplayed actions)

-- single shot base locate (all cardinality)
locateElmsUnchecked ::
  forall m.
  (Monad m) =>
  LocParams m ->
  LeafCardinality ->
  RoleJSSecondPass ->
  CompoundLocator HttpLoc ->
  m [ElementId]
locateElmsUnchecked actions leafCardinality rolesSecondPass loc =
  LST.nub
    <$> case loc of
      LI.LeafC cl ->
        locateLeaf actions rolesSecondPass leafCardinality cl
      LI.ContainsC {container, contained} -> do
        containers <- locateAll' rolesSecondPass container
        locateContained containers contained
      LI.AllC {elms = locs} -> do
        let (l :| ls) = locs
            step acc loc' =
              if P.null acc
                then pure []
                else LST.intersect acc <$> locateAll' rolesSecondPass loc'
        initial <- locateAll' rolesSecondPass l
        foldM step initial ls
      LI.AnyC {elms = locs} ->
        join <$> traverse (\l -> locateAll' rolesSecondPass l) (toList locs)
  where
    locateAll' = locateElmsUnchecked actions FindAll

    locateContained :: [ElementId] -> CompoundLocator HttpLoc -> m [ElementId]
    locateContained containerIds subLoc = do
      containedResults <-
        traverse
          (\containerId -> locateElmsUnchecked (setBaseElement (Just $ Document containerId) actions) FindAll rolesSecondPass subLoc)
          containerIds
      pure $ join containedResults

httpLocateSingleton ::
  forall m.
  (Monad m) =>
  LocParams m ->
  CompoundLocator HttpLoc ->
  m (Either PartialLocateException [ElementId])
httpLocateSingleton prms loc = do
  case loc of
    LI.LeafC ll -> do
      let leafCard =
            if prms.singletonCardinality == First
              && prms.jsRecheckDisplayed /= DisplayedCheckAlways
              then FindFirst
              else FindAll
      lr <- locateLeaf prms secondPassOnInitial leafCard ll
      filtered <- chkElmsSingleton lr
      case filtered of
        [] ->
          if prms.extendedRoleLocation == ExtLocateSingletonMiss && isRole
            then do
              missRetryRslt <- locateLeaf prms DoRoleJSSecondPass FindAll ll
              retryChked <- chkElmsSingleton missRetryRslt
              case retryChked of
                [] -> pure $ Left elementNotFoundError
                [x] -> pure $ Right [x]
                (x : xs) ->
                  if isUnique
                    then pure $ Left (AmbiguousLocator ("Multiple elements found matching locator: " <> txt (x : xs)))
                    else pure $ Right [x]
            else pure $ Left elementNotFoundError
        [x] -> pure $ Right [x]
        elms@(x : _xs) ->
          if isUnique
            then pure $ Left (AmbiguousLocator ("Multiple elements found matching locator: " <> txt elms))
            else pure $ Right [x]
    _ ->
      Right <$> locateElmsUnchecked prms FindAll secondPassOnInitial loc
  where
    isUnique = prms.singletonCardinality == Unique
    isRole = case loc of
      LI.LeafC RoleHttp {} -> True
      _ -> False
    secondPassOnInitial = case prms.extendedRoleLocation of
      ExtLocateNever -> NoRoleJSSecondPass
      ExtLocateSingletonMiss -> NoRoleJSSecondPass
      ExtLocateAlways -> DoRoleJSSecondPass

    chkElmsSingleton elms =
      if wantRecheck
        then chkRefilterSingleton prms elms
        else pure elms
      where
        wantRecheck =
          shouldRunDisplayedCheck prms.jsRecheckDisplayed (prms.singletonCardinality == Unique)

elementNotFoundError :: PartialLocateException
elementNotFoundError = ElementNotFound "No element found matching locator."

httpLocateAll ::
  forall m.
  (Monad m) =>
  LocParams m ->
  CompoundLocator HttpLoc ->
  m (Either PartialLocateException [ElementId])
httpLocateAll prms loc = do
  let secondPassOnInitial = case prms.extendedRoleLocation of
        ExtLocateNever -> NoRoleJSSecondPass
        ExtLocateSingletonMiss -> NoRoleJSSecondPass
        ExtLocateAlways -> DoRoleJSSecondPass
  elms <- locateElmsUnchecked prms FindAll secondPassOnInitial loc
  if shouldRunDisplayedCheck prms.jsRecheckDisplayed False
    then Right <$> jsFilterDisplayed prms elms
    else pure $ Right elms

data SingletonCheckResult
  = SingletonSuccess {elms :: [ElementId]}
  | Missing {elms :: [ElementId]}
  | Ambiguous {elms :: [ElementId]}
  deriving (Show, Eq, Ord)

toSelector :: HttpLoc -> Selector
toSelector = \case
  CSSHttp {value} -> HTTPP.CSS value
  XPathHttp {value} -> HTTPP.XPath value
  RoleHttp {xpath} -> HTTPP.XPath xpath

notNull :: [a] -> Bool
notNull = not . P.null

findByRoleIndirect ::
  forall m.
  (Monad m) =>
  LocParams m ->
  LeafCardinality ->
  RoleLocator ->
  m [ElementId]
findByRoleIndirect actions lc roleLoc =
  case roleLoc of
    -- role type has no name / label so nothing to do
    RoleType {} -> pure []
    _ -> do
      labelledByElms <- findRoleByAriaLabledBy actions lc roleLoc
      if lc == FindFirst && notNull labelledByElms
        then pure labelledByElms
        else do
          forElms <- findRoleByForLabel actions lc roleLoc
          pure . nubOrd $ mconcat [labelledByElms, forElms]

findRoleByAriaLabledBy ::
  forall m.
  (Monad m) =>
  LocParams m ->
  LeafCardinality ->
  RoleLocator ->
  m [ElementId]
findRoleByAriaLabledBy prms lc roleLoc =
  case roleLoc of
    RoleType {} -> pure []
    _ -> do
      candidates <-
        -- all elms that match role and have an aria-labelledby attribute
        prms.findElements (HTTPP.XPath $ xPathRelativePrefix <> LI.roleTypeOnlyXPath roleLoc <> "[@aria-labelledby]")
      r <- filterElms lc labledByMatchesRoleText candidates
      prms.trace $ RoleSecondPassLabeledBy roleLoc r
      pure r
      where
        -- Resolve aria-labelledby on @eid@: split on whitespace to get ID-refs,
        -- look up the text of each referenced element, concatenate with spaces,
        -- and compare (after stripping) to @targetName@.
        labledByMatchesRoleText :: ElementId -> m Bool
        labledByMatchesRoleText eid =
          prms.getElementAttribute eid "aria-labelledby"
            >>= \case
              Nothing -> pure False
              Just lblIds -> do
                mappedTxts <- traverse textForId $ T.words lblIds
                pure $ T.strip (T.unwords $ catMaybes mappedTxts) == T.strip roleLoc.name

        -- Find the element whose @id@ matches @idRef@ and return its text, or
        -- 'Nothing' if no such element exists.
        textForId :: Text -> m (Maybe Text)
        textForId idRef = do
          elms <- prms.findElements . HTTPP.XPath $ xPathRelativePrefix <> "*[@id='" <> idRef <> "']"
          case elms of
            [] -> pure Nothing
            (e : _) -> Just <$> prms.getElementText e

findRoleByForLabel ::
  forall m.
  (Monad m) =>
  LocParams m ->
  LeafCardinality ->
  RoleLocator ->
  m [ElementId]
findRoleByForLabel actions lc roleLoc =
  case roleLoc of
    RoleType {} -> pure []
    _ -> do
      candidates <-
        -- has an @id and matches the role name
        actions.findElements $ HTTPP.XPath $ xPathRelativePrefix <> LI.roleTypeOnlyXPath roleLoc <> "[@id]"
      r <- filterElms lc forTxtMatchesId candidates
      actions.trace $ RoleSecondPassFor roleLoc r
      pure r
      where
        forTxtMatchesId :: ElementId -> m Bool
        forTxtMatchesId eid = do
          mId <- actions.getElementAttribute eid "id"
          case mId of
            Nothing -> pure False
            Just idVal -> do
              labels <- actions.findElements . HTTPP.XPath $ xPathRelativePrefix <> "label[@for='" <> idVal <> "']"
              case labels of
                [] -> pure False
                (lbl : _) -> do
                  labelText <- actions.getElementText lbl
                  pure $ T.strip labelText == T.strip roleLoc.name

filterElms :: forall m. (Monad m) => LeafCardinality -> (ElementId -> m Bool) -> [ElementId] -> m [ElementId]
filterElms lc matcher = recurse []
  where
    recurse :: [ElementId] -> [ElementId] -> m [ElementId]
    recurse acc rem' =
      if lc == FindFirst && notNull acc
        then
          pure acc
        else case rem' of
          [] -> pure $ P.reverse acc
          (e : es) -> do
            matches <- matcher e
            recurse (if matches then e : acc else acc) es
