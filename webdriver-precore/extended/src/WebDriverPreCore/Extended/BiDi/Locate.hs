module WebDriverPreCore.Extended.BiDi.Locate
  ( BiDiLocateOpts (..),
    LocateActions (..),
    WDBiDITrace (..),
    BaseLocateOpts (..),
    locate,
    locateAll,
    locateFromElement,
    locateAllFromElement,
  )
where

import Control.Exception (Exception)
import Control.Monad (filterM, foldM, join)
import Data.Bifunctor (bimap)
import Data.List qualified as LST
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, toList)
import Data.Text
import Data.Text qualified as T
import Data.Word (Word8)
import GHC.Stack (HasCallStack)
import WebDriverPreCore.BiDi.Protocol qualified as BiDiP
import WebDriverPreCore.Common.Protocol (JSUInt)
import WebDriverPreCore.Extended.BiDi.Base.Protocol (SerializationOptions, SharedReference (..))
import WebDriverPreCore.Extended.Common.Locate
  ( BiDiLoc (..),
    CaseSensitivity (..),
    CompoundLocator,
    DisplayedCheck (..),
    LeafCardinality (..),
    LocateException (..),
    Locator,
    MatchType (..),
    PartialLocateException,
    RoleLocator (..),
    SingletonCardinality (..),
    addLocToException,
    displayedFunctionDeclaration,
    filterDisplayed,
    roleLabelText,
    runLoc,
    shouldRunDisplayedCheck,
  )
import WebDriverPreCore.Extended.Common.Locate qualified as LI
import WebDriverPreCore.Utils.Utils (bindRight, txt)
import Prelude as P hiding (log)

-- TODO

-- 9. retries / wait / logging / recovery Http - need directives eg. log pagesource
--   -- should this be an asyc race
-- 10. retry tests

-- 11. adapt retries to Bidi

-- | Options for singleton locate functions ('locateHttp', 'locateFromElementHttp').
data BiDiLocateOpts = MkBiDiLocateOpts
  { jsRecheckDisplayed :: DisplayedCheck,
    singletonCardinality :: SingletonCardinality,
    mkDefaultLoc :: Text -> Locator
  }

-- | Actions for singleton locate functions ('locateHttp', 'locateFirstHttp', 'locateFromElementHttp').
data LocateActions m = MkLocateActions
  { catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: WDBiDITrace -> m (),
    locateNodes :: BiDiP.LocateNodes -> m BiDiP.LocateNodesResult,
    scriptCallFunction :: BiDiP.CallFunction -> m BiDiP.EvaluateResult,
    getElementText :: SharedReference -> m Text
  }

data LocParams m = MkLocParams
  { catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: WDBiDITrace -> m (),
    locateNodes :: BiDiP.LocateNodes -> m BiDiP.LocateNodesResult,
    scriptCallFunction :: BiDiP.CallFunction -> m BiDiP.EvaluateResult,
    getElementText :: SharedReference -> m Text,
    context :: BiDiP.BrowsingContext,
    startNodes :: Maybe [SharedReference],
    defaultLoc :: Text -> Locator,
    jsRecheckDisplayed :: DisplayedCheck,
    singletonCardinality :: SingletonCardinality
  }

data BaseLocateOpts = MkBaseLocateOpts
  { maxNodeCount :: Maybe JSUInt,
    serializationOptions :: Maybe SerializationOptions,
    startNodes :: Maybe [SharedReference]
  }
  deriving (Show, Eq)

data WDBiDITrace
  = Prepared
      { loc :: Locator,
        reducedLoc :: CompoundLocator BiDiLoc
      }
  | PrepareFailed
      { loc :: Locator,
        error :: LI.InvalidLocator
      }
  | LeafLocate
      { selector :: BiDiP.Locator,
        cardinality :: LeafCardinality,
        found :: [BiDiP.NodeRemoteValue]
      }
  | JSDisplayedCheck
      { beforeCheck :: [BiDiP.NodeRemoteValue],
        afterCheck :: [BiDiP.NodeRemoteValue]
      }
  deriving (Show, Eq)

-- context :: BrowsingContext,
--   locator :: Locator,

mkLocParams :: BiDiLocateOpts -> BiDiP.BrowsingContext -> LocateActions m -> LocParams m
mkLocParams MkBiDiLocateOpts {mkDefaultLoc = defaultLoc, singletonCardinality, jsRecheckDisplayed} context MkLocateActions {..} =
  MkLocParams
    { defaultLoc,
      singletonCardinality,
      jsRecheckDisplayed,
      context,
      startNodes = Nothing,
      ..
    }

locatePrimative :: (Applicative m) => LocateActions m -> BiDiP.BrowsingContext -> BaseLocateOpts -> BiDiP.Locator -> m (Either PartialLocateException BiDiP.LocateNodesResult)
locatePrimative MkLocateActions {catch, locateNodes} context MkBaseLocateOpts {maxNodeCount, serializationOptions, startNodes} locator =
  runLoc
    catch
    locateNodes
    BiDiP.MkLocateNodes
      { context,
        locator,
        maxNodeCount,
        serializationOptions,
        startNodes
      }

-- | Locate a unique or first-matching element from the document root.
locate :: forall m. (Monad m) => LocateActions m -> BiDiLocateOpts -> BiDiP.BrowsingContext -> Locator -> m (Either LocateException BiDiP.NodeRemoteValue)
locate actions opts context = runBiDiAction actions opts context Nothing biDiLocateSingleton

-- | Locate all matching elements from the document root.
locateAll :: forall m. (Monad m) => LocateActions m -> BiDiLocateOpts -> BiDiP.BrowsingContext -> Locator -> m (Either LocateException [BiDiP.NodeRemoteValue])
locateAll actions opts context = runBiDiAction actions opts context Nothing biDiLocateAll

-- | Locate a unique or first-matching element rooted at a given element.
locateFromElement :: forall m. (Monad m) => LocateActions m -> BiDiLocateOpts -> BiDiP.BrowsingContext -> SharedReference -> Locator -> m (Either LocateException BiDiP.NodeRemoteValue)
locateFromElement actions opts context sharedRef = runBiDiAction actions opts context (Just sharedRef) biDiLocateSingleton

-- | Locate all matching elements rooted at a given element.
locateAllFromElement :: forall m. (Monad m) => LocateActions m -> BiDiLocateOpts -> BiDiP.BrowsingContext -> SharedReference -> Locator -> m (Either LocateException [BiDiP.NodeRemoteValue])
locateAllFromElement actions opts context sharedRef = runBiDiAction actions opts context (Just sharedRef) biDiLocateAll

-- | Common implementation for all public BiDi locate functions. This transforms
--   the user-facing 'Locator' into a 'CompoundLocator' of BiDi leaf locators and
--   runs it via 'locatePrimative', wrapping any driver / pre-locate exceptions.
runBiDiAction ::
  forall m r.
  (Monad m) =>
  LocateActions m ->
  BiDiLocateOpts ->
  BiDiP.BrowsingContext ->
  -- | start node (root element)
  Maybe SharedReference ->
  (LocParams m -> CompoundLocator BiDiLoc -> m (Either PartialLocateException r)) ->
  Locator ->
  m (Either LocateException r)
runBiDiAction actions@MkLocateActions {catch} opts context mRootId locateAction loc = do
  let p@MkLocParams {trace} = setBaseElement mRootId $ mkLocParams opts context actions
  case LI.transformBiDi p.defaultLoc loc of
    -- log failure if the transformation failed
    Left err -> do
      trace (PrepareFailed loc err)
      pure $ Left (InvalidLocator err)
    -- run the locator if the transformation succeeded
    Right compoundLoc -> do
      trace (Prepared loc compoundLoc)
      catch
        ( catch
            (bimap (addLocToException loc) id <$> locateAction p compoundLoc)
            (pure . Left . addLocToException loc . DriverException)
        )
        (pure . Left . addLocToException loc . DriverException)

-- | Set the start node (root element) used by the locate.
setBaseElement :: Maybe SharedReference -> LocParams m -> LocParams m
setBaseElement mRootId act@MkLocParams {..} =
  maybe act (\rootId -> MkLocParams {startNodes = Just [rootId], ..}) mRootId

-- | Recover the underlying 'LocateActions' from the extended params.
mkLocateActions :: LocParams m -> LocateActions m
mkLocateActions MkLocParams {catch, trace, locateNodes, scriptCallFunction, getElementText} = MkLocateActions {catch, trace, locateNodes, scriptCallFunction, getElementText}

-- | Locate a single node. Cardinality checks are deferred until the query
--   completes; for 'First' the driver is asked for at most one node, while for
--   'Unique' all matches are fetched so ambiguity can be reported.
biDiLocateSingleton ::
  forall m.
  (Monad m) =>
  LocParams m ->
  CompoundLocator BiDiLoc ->
  m (Either PartialLocateException BiDiP.NodeRemoteValue)
biDiLocateSingleton prms loc = do
  let singletonCardinality = prms.singletonCardinality
      jsRecheckDisplayed = prms.jsRecheckDisplayed
      startNodes = prms.startNodes
      fetchAll = singletonCardinality == Unique || jsRecheckDisplayed == DisplayedCheckAlways
      baseOpts =
        MkBaseLocateOpts
          { maxNodeCount = case (fetchAll, loc) of
              (False, LI.LeafC leafLoc) | not (needsTextFilter leafLoc) -> Just 1
              _ -> Nothing,
            serializationOptions = Nothing,
            startNodes
          }
  locateElmsBiDi prms baseOpts loc
    >>= bindRight
      \nodes ->
        ( if shouldRunDisplayedCheck jsRecheckDisplayed (singletonCardinality == Unique)
            then case nodes of
              [] -> pure $ Right []
              [_] -> pure $ Right nodes
              _ -> jsFilterDisplayed prms nodes
            else pure $ Right nodes
        )
          >>= bindRight
            \case
              [] -> pure $ Left elementNotFound
              (x : xs) ->
                case singletonCardinality of
                  Unique
                    | not (P.null xs) -> pure $ Left (AmbiguousLocator ("Multiple elements found matching locator: " <> txt (x : xs)))
                    | otherwise -> pure $ Right x
                  First -> pure $ Right x

-- | Locate all matching nodes.
biDiLocateAll ::
  forall m.
  (Monad m) =>
  LocParams m ->
  CompoundLocator BiDiLoc ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
biDiLocateAll prms loc = do
  let startNodes = prms.startNodes
      jsRecheckDisplayed = prms.jsRecheckDisplayed
      baseOpts =
        MkBaseLocateOpts
          { maxNodeCount = Nothing,
            serializationOptions = Nothing,
            startNodes
          }
  locateElmsBiDi prms baseOpts loc
    >>= bindRight
      \nodes ->
        if shouldRunDisplayedCheck jsRecheckDisplayed False
          then jsFilterDisplayed prms nodes
          else pure $ Right nodes

-- | Locate all matching nodes for a compound locator, with no cardinality filtering.
locateElmsBiDi ::
  forall m.
  (Monad m) =>
  LocParams m ->
  BaseLocateOpts ->
  CompoundLocator BiDiLoc ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
locateElmsBiDi prms baseOpts loc =
  fmap (fmap LST.nub) $
    case loc of
      LI.LeafC cl -> locateLeafBiDi prms baseOpts cl
      LI.ContainsC {container, contained} -> do
        containers <- locateElmsBiDi prms baseOpts container
        case containers of
          Left e -> pure $ Left e
          Right containerIds -> locateContained containerIds contained
      LI.AllC {elms = locs} -> do
        let (l :| ls) = locs
            step acc loc' =
              case acc of
                Left e -> pure $ Left e
                Right elms ->
                  if P.null elms
                    then pure $ Right []
                    else do
                      res <- locateElmsBiDi prms baseOpts loc'
                      case res of
                        Left e -> pure $ Left e
                        Right res' -> pure $ Right (LST.intersect elms res')
        initial <- locateElmsBiDi prms baseOpts l
        foldM step initial ls
      LI.AnyC {elms = locs} -> do
        results <- traverse (locateElmsBiDi prms baseOpts) (toList locs)
        pure $ fmap join $ sequenceA results
  where
    locateContained :: [BiDiP.NodeRemoteValue] -> CompoundLocator BiDiLoc -> m (Either PartialLocateException [BiDiP.NodeRemoteValue])
    locateContained containerIds subLoc = do
      containedResults <-
        traverse
          ( \containerId ->
              case nodeToSharedRef containerId of
                Just ref -> locateElmsBiDi prms (setStartNodes baseOpts (Just [ref])) subLoc
                Nothing -> pure $ Right []
          )
          containerIds
      pure $ sequenceA containedResults >>= \results -> Right (join results)

-- | Run a single BiDi locateNodes command for a leaf locator.
locateLeafBiDi ::
  forall m.
  (Monad m) =>
  LocParams m ->
  BaseLocateOpts ->
  BiDiLoc ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
locateLeafBiDi prms baseOpts loc =
  case loc of
    InnerTextBiDi {value, matchType, caseSensitivity, maxDepth} ->
      locateInnerTextBiDi prms baseOpts value matchType caseSensitivity maxDepth
    CSSBiDi {} -> leafLoc
    XPathBiDi {} -> leafLoc
    RoleBiDi {roleSpec} -> locateRoleBiDi prms baseOpts roleSpec
    ContextBiDi {} -> leafLoc
  where
    leafLoc = runLeafLocator prms baseOpts (toBiDiLocator loc)

-- | Locate nodes matching a role locator. Roles with ARIA synonyms retry each
--   synonym when the canonical role finds no nodes.
locateRoleBiDi ::
  forall m.
  (Monad m) =>
  LocParams m ->
  BaseLocateOpts ->
  RoleLocator ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
locateRoleBiDi prms baseOpts roleSpec =
  case roleSpec of
    RoleName {} -> runLeafLocator prms baseOpts (roleToAccessibility roleSpec)
    RoleType {role} -> locateRoleWithSynonyms prms baseOpts roleSpec (LI.getSynonyms role)
    RoleFull {role} -> locateRoleWithSynonyms prms baseOpts roleSpec (LI.getSynonyms role)

-- | Locate using the canonical role first, then each synonym in turn until one
--   returns nodes (or all are exhausted).
locateRoleWithSynonyms ::
  forall m.
  (Monad m) =>
  LocParams m ->
  BaseLocateOpts ->
  RoleLocator ->
  [Text] ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
locateRoleWithSynonyms prms baseOpts roleLoc synonyms = do
  found <- runLeafLocator prms baseOpts (roleToAccessibility roleLoc)
  case found of
    Left e -> pure $ Left e
    Right [] -> trySynonyms synonyms
    Right elms -> pure $ Right elms
  where
    trySynonyms [] = pure $ Right []
    trySynonyms (syn : rest) = do
      found <- runLeafLocator prms baseOpts (overrideRoleLabel syn roleLoc)
      case found of
        Left e -> pure $ Left e
        Right [] -> trySynonyms rest
        Right elms -> pure $ Right elms

-- | Run a single BiDi locateNodes command for a directly-supported BiDi locator.
runLeafLocator ::
  forall m.
  (Monad m) =>
  LocParams m ->
  BaseLocateOpts ->
  BiDiP.Locator ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
runLeafLocator prms baseOpts bidiLoc = do
  let trace = prms.trace
      context = prms.context
  rslt <- locatePrimative (mkLocateActions prms) context baseOpts bidiLoc
  case rslt of
    Left e -> pure $ Left e
    Right (BiDiP.MkLocateNodesResult found) -> do
      trace $ LeafLocate bidiLoc FindAll found
      pure $ Right found

-- | Locate nodes matching an InnerText leaf locator. BiDi natively supports
--   Full and Partial matching; 'Starts' and 'Wildcard' are implemented with a
--   Partial pre-filter followed by a text-based filter over the results.
locateInnerTextBiDi ::
  forall m.
  (Monad m) =>
  LocParams m ->
  BaseLocateOpts ->
  Text ->
  MatchType ->
  CaseSensitivity ->
  Maybe Word8 ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
locateInnerTextBiDi prms baseOpts value matchType cs maxDepth =
  case matchType of
    Full -> leafInnerTxtLocate BiDiP.Full
    Partial -> leafInnerTxtLocate BiDiP.Partial
    Starts -> do
      found <- leafInnerTxtLocate BiDiP.Partial
      case found of
        Left e -> pure $ Left e
        Right elms -> Right <$> filterByText prms (startsMatch cs value) elms
    Wildcard -> locateWildcardInnerTextBiDi
  where
    leafInnerTxtLocate mt = runLeafLocator prms baseOpts $ innerTextLocator cs (Just mt) value maxDepth

    locateWildcardInnerTextBiDi =
      case nonEmpty (wildcardFragments value) of
        -- "*" / "**" etc: every element that has inner text
        Nothing -> runLeafLocator prms baseOpts $ BiDiP.XPath {value = allTextXPath maxDepth}
        -- "*Blahh", "Blahh", "Blahh*", "*Blahh*": resolve to Partial
        Just (single :| []) -> runLeafLocator prms baseOpts $ innerTextLocator cs (Just BiDiP.Partial) single maxDepth
        -- multiple fragments: Partial on the longest, then a text-based glob filter
        Just fragments -> do
          let longest = longestFragment fragments
          found <- runLeafLocator prms baseOpts $ innerTextLocator cs (Just BiDiP.Partial) longest maxDepth
          case found of
            Left e -> pure $ Left e
            Right elms -> Right <$> filterByText prms (wildcardMatch cs value) elms

-- | Whether locating this leaf requires a text-based post-filter, so the
--   pre-filter query must return every candidate rather than just the first.
needsTextFilter :: BiDiLoc -> Bool
needsTextFilter = \case
  InnerTextBiDi {matchType} -> matchType == Starts || matchType == Wildcard
  _ -> False

-- | Filter located nodes by reading their text and keeping those matching a predicate.
filterByText ::
  forall m.
  (Monad m) =>
  LocParams m ->
  (Text -> Bool) ->
  [BiDiP.NodeRemoteValue] ->
  m [BiDiP.NodeRemoteValue]
filterByText MkLocParams {getElementText} predicate =
  filterM predicate'
  where
    predicate' :: BiDiP.NodeRemoteValue -> m Bool
    predicate' = maybe (pure False) (fmap predicate . getElementText) . nodeToSharedRef

-- | Post-filter located nodes by the WebDriver "element displayed" algorithm,
--   running the shared 'displayedFunctionDeclaration' through @script.callFunction@.
jsFilterDisplayed ::
  forall m.
  (Monad m) =>
  LocParams m ->
  [BiDiP.NodeRemoteValue] ->
  m (Either PartialLocateException [BiDiP.NodeRemoteValue])
jsFilterDisplayed MkLocParams {context, catch, trace, scriptCallFunction} nodes =
  catch
    ( do
        filtered <- filterDisplayed runScript nodes
        trace $ JSDisplayedCheck {beforeCheck = nodes, afterCheck = filtered}
        pure $ Right filtered
    )
    (pure . Left . DriverException)
  where
    runScript :: [BiDiP.NodeRemoteValue] -> m [Bool]
    runScript nodes' =
      toBools
        <$> scriptCallFunction
          BiDiP.MkCallFunction
            { functionDeclaration = displayedFunctionDeclaration,
              awaitPromise = False,
              target = BiDiP.ContextTarget (BiDiP.MkContextTarget {context, sandbox = Nothing}),
              arguments = Just [BiDiP.ArrayLocalValue (BiDiP.MkArrayLocalValue {typ = "array", value = BiDiP.MkListLocalValue (nodeToLocalValue <$> nodes')})],
              resultOwnership = Nothing,
              serializationOptions = Nothing,
              this = Nothing
            }

-- | Convert a located node into a @script.callFunction@ local value, erroring
--   if the node has no shared reference (which would make it unusable as an
--   argument to the displayed-check script).
nodeToLocalValue :: BiDiP.NodeRemoteValue -> BiDiP.LocalValue
nodeToLocalValue =
  maybe
    (error "library defect - jsFilterDisplayed: located node has no shared reference")
    (BiDiP.RemoteReference . BiDiP.SharedRemoteReference)
    . nodeToSharedRef

-- | Decode the boolean array returned by 'displayedFunctionDeclaration' from a
--   @script.callFunction@ result.
toBools :: BiDiP.EvaluateResult -> [Bool]
toBools = \case
  BiDiP.EvaluateResultSuccess {result = BiDiP.ArrayValue {value = Just items}} ->
    remoteToBool <$> items
  other ->
    error $ "library defect - jsFilterDisplayed: script.callFunction returned unexpected value (expected [Bool]) - got:\n  " <> P.show other
  where
    remoteToBool :: BiDiP.RemoteValue -> Bool
    remoteToBool = \case
      BiDiP.PrimitiveValue (BiDiP.BooleanValue b) -> b
      other -> error $ "library defect - jsFilterDisplayed: unexpected displayed result element:\n  " <> P.show other

-- | Build a BiDi InnerText locator with the given matching configuration.
innerTextLocator :: CaseSensitivity -> Maybe BiDiP.MatchType -> Text -> Maybe Word8 -> BiDiP.Locator
innerTextLocator cs matchType value mDepth =
  BiDiP.InnerText
    { value,
      ignoreCase = Just $
        case cs of
          CaseSensitive -> False
          CaseInsensitive -> True,
      matchType,
      maxDepth = fmap fromIntegral mDepth
    }

-- | XPath selecting every element that has non-empty text content.
allTextXPath :: Maybe Word8 -> Text
allTextXPath = \case
  Nothing -> ".//*[normalize-space(.) != '']"
  Just d -> ".//*[normalize-space(.) != '' and count(ancestor::*) <= " <> txt d <> "]"

-- | The non-empty fragments of a wildcard pattern split on '*'.
wildcardFragments :: Text -> [Text]
wildcardFragments = P.filter (not . T.null) . T.splitOn "*"

-- | The longest fragment of a wildcard pattern (used for the Partial pre-filter).
--   The pattern must have at least one non-empty fragment.
longestFragment :: NonEmpty Text -> Text
longestFragment (x :| xs) = LST.foldl' longest x xs
  where
    longest a b = if T.length b > T.length a then b else a

-- | Apply the locator's case sensitivity to a value for matching.
normText :: CaseSensitivity -> Text -> Text
normText = \case
  CaseSensitive -> id
  CaseInsensitive -> T.toLower

-- | Does @txt@ start with @prefix@ (honouring case sensitivity)?
startsMatch :: CaseSensitivity -> Text -> Text -> Bool
startsMatch cs prefix text = normText cs prefix `T.isPrefixOf` normText cs text

-- | Does @text@ match the wildcard pattern @pat@ ('*' matches any run of characters)?
wildcardMatch :: CaseSensitivity -> Text -> Text -> Bool
wildcardMatch cs pat text =
  globMatch (normText cs pat) (normText cs text)
  where
    globMatch :: Text -> Text -> Bool
    globMatch pat' txt' =
      case T.splitOn "*" pat' of
        [] -> True
        [single] -> single == txt'
        leading : middle ->
          T.isPrefixOf leading txt'
            && match middle (T.drop (T.length leading) txt')

    match :: [Text] -> Text -> Bool
    match fragments remaining =
      case fragments of
        [] -> True
        [lastFrag] -> T.isSuffixOf lastFrag remaining
        frag : rest
          | T.null frag -> match rest remaining -- "**" collapses to "*"
          | otherwise ->
              case T.breakOn frag remaining of
                (_, after)
                  | T.null after -> False
                  | otherwise -> match rest (T.drop (T.length frag) after)

-- | Convert an extended BiDi leaf locator to a BiDi protocol locator.
toBiDiLocator :: BiDiLoc -> BiDiP.Locator
toBiDiLocator = \case
  CSSBiDi {value} -> BiDiP.CSS {value}
  XPathBiDi {value} -> BiDiP.XPath {value}
  ContextBiDi {context} -> BiDiP.Context {context}
  RoleBiDi {roleSpec} -> roleToAccessibility roleSpec
  -- 'InnerTextBiDi' is handled by 'locateInnerTextBiDi'; this case is only a
  -- total fallback so 'toBiDiLocator' stays exhaustive.
  InnerTextBiDi {value, caseSensitivity, maxDepth} ->
    innerTextLocator caseSensitivity (Just BiDiP.Partial) value maxDepth

-- | Map a role locator onto a BiDi accessibility locator.
roleToAccessibility :: RoleLocator -> BiDiP.Locator
roleToAccessibility = \case
  RoleFull {role, name} ->
    BiDiP.Accessibility {name = Just name, role = Just (roleLabelText role)}
  RoleType {role} ->
    BiDiP.Accessibility {name = Nothing, role = Just (roleLabelText role)}
  RoleName {name} ->
    BiDiP.Accessibility {name = Just name, role = Nothing}

-- | Like 'roleToAccessibility', but with an explicit role label, allowing ARIA
--   synonyms (e.g. @img@ for @image@) to be used in retries.
overrideRoleLabel :: Text -> RoleLocator -> BiDiP.Locator
overrideRoleLabel roleLabel = \case
  RoleFull {name} ->
    BiDiP.Accessibility {name = Just name, role = Just roleLabel}
  RoleType {} ->
    BiDiP.Accessibility {name = Nothing, role = Just roleLabel}
  RoleName {name} ->
    BiDiP.Accessibility {name = Just name, role = Nothing}

-- | Update the start nodes used by the base locate options.
setStartNodes :: BaseLocateOpts -> Maybe [SharedReference] -> BaseLocateOpts
setStartNodes MkBaseLocateOpts {..} startNodes' = MkBaseLocateOpts {startNodes = startNodes', ..}

-- | Convert a located node into a 'SharedReference' for use as a start node,
--   returning 'Nothing' if the node has no shared id.
nodeToSharedRef :: BiDiP.NodeRemoteValue -> Maybe SharedReference
nodeToSharedRef (BiDiP.MkNodeRemoteValue {sharedId, handle}) =
  MkSharedReference <$> sharedId <*> pure handle <*> pure Nothing

elementNotFound :: PartialLocateException
elementNotFound = ElementNotFound "No element found matching locator."
