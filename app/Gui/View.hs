{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RecordWildCards #-}

-- | The main window.
--
-- A release is shown as a track of four stops (version, tag, candidate,
-- published). Each stop is a control: clicking the one the release is at
-- takes the next step, and clicking one it has passed makes that stop's
-- result again -- the tag and tarball replaced, a candidate on Hackage
-- republished. Beside the track, one button repeats the next step and
-- another offers what else fits the moment. Everything else a release can
-- need (checks, rebuilds, documentation) waits in a menu, and build settings
-- live in the settings dialog. Work runs in the background; a one-line
-- activity bar reports it, and opens onto the log.
module Gui.View
  ( ViewCache
  , newViewCache
  , appView
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, join, unless, void, when)
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, findIndex)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (for)
import Cabalist.Config
import Cabalist.Hackage
import Cabalist.Keyring (keyringName)
import Cabalist.Package
import Cabalist.Release (Credentials (..), Options (..))
import Cabalist.Status
import Cabalist.Version (Bump (..), bumpLabel, bumpVersion)
import GHC.Clock (getMonotonicTime)
import Gui.State
import Gui.Style
import NanoUI
import NanoUI.Backend.Sdl (FileDialogId, FileDialogResult (..), askOpenFolderDialog, defaultFileDialogOptions, pollFileDialogUi, setSdlUiScale)
import NanoUI.Shortcut qualified as K
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), customWidget, defaultCustomWidgetSpec, runCanvasFor)
import System.FilePath (takeFileName, (</>))
import System.Info (os)
import System.Process (spawnProcess)

--------------------------------------------------------------------------------
-- Caches kept between frames

data ViewCache = ViewCache
  { vcVars :: !Vars
  , vcFolderDialog :: !(IORef (Maybe FileDialogId))
  , vcListWid :: !(IORef (Maybe WidgetId))
  , vcLogWid :: !(IORef (Maybe WidgetId))
  , vcInitialPath :: !FilePath
  , vcOpened :: !(IORef Bool)
  -- ^ Whether the initial repository has been opened yet.
  , vcFailSeen :: !(IORef Int)
  -- ^ The newest failed job the log has been opened for.
  , vcAutoJob :: !(IORef (Maybe Int))
  -- ^ A failed job the log was turned to without being asked, which it
  -- leaves once newer work starts.
  }

newViewCache :: FilePath -> IO ViewCache
newViewCache initial = do
  vcVars <- newVars
  vcFolderDialog <- newIORef Nothing
  vcListWid <- newIORef Nothing
  vcLogWid <- newIORef Nothing
  vcOpened <- newIORef False
  vcFailSeen <- newIORef 0
  vcAutoJob <- newIORef Nothing
  pure ViewCache {vcInitialPath = initial, ..}

--------------------------------------------------------------------------------
-- One frame's inputs

put :: Eq a => Var a -> a -> NanoUI ()
put = writeVar

-- | A release the user must confirm.
data Pending = Pending
  { pendingTitle :: !Text
  , pendingSteps :: ![(Package, Action)]
  }
  deriving (Eq)

data Vars = Vars
  { selected :: !(Var (Maybe Text))
  -- ^ The package whose release shows.
  , selecting :: !(Var Bool)
  -- ^ Whether the list shows checkboxes, for releasing several at once.
  , checked :: !(Var (Set Text))
  , selectedJob :: !(Var (Maybe Int))
  , logOpen :: !(Var Bool)
  , moreOpen :: !(Var Bool)
  , detailsOpen :: !(Var Bool)
  , bumpFor :: !(Var (Maybe Text))
  , bumpChoice :: !(Var Int)
  , bumpCommit :: !(Var Bool)
  , pending :: !(Var (Maybe Pending))
  , loginOpen :: !(Var Bool)
  , loginMode :: !(Var Int)
  , loginUser :: !(Var Text)
  , loginPass :: !(Var Text)
  , loginToken :: !(Var Text)
  , loginRemember :: !(Var Bool)
  , settingsOpen :: !(Var Bool)
  , formatDraft :: !(Var Text)
  , remoteDraft :: !(Var Text)
  , hlintDraft :: !(Var Bool)
  , buildDraft :: !(Var Bool)
  , siblingsDraft :: !(Var Bool)
  , dryRunDraft :: !(Var Bool)
  , scaleDraft :: !(Var Int)
  -- ^ An index into 'uiScales'.
  , logSticky :: !(Var Bool)
  , logPrevY :: !(Var Float)
  , logWidest :: !(Var (Int, Int, Text))
  -- ^ The job, how many of its lines have been looked at, and the longest of
  -- them, tabs expanded. Logs only grow, so each line is looked at once.
  }

newVars :: IO Vars
newVars = do
  selected <- newVar Nothing
  selecting <- newVar False
  checked <- newVar Set.empty
  selectedJob <- newVar Nothing
  logOpen <- newVar False
  moreOpen <- newVar False
  detailsOpen <- newVar False
  bumpFor <- newVar Nothing
  bumpChoice <- newVar (fromEnum BumpD)
  bumpCommit <- newVar True
  pending <- newVar Nothing
  loginOpen <- newVar False
  loginMode <- newVar 0
  loginUser <- newVar ""
  loginPass <- newVar ""
  loginToken <- newVar ""
  loginRemember <- newVar False
  settingsOpen <- newVar False
  formatDraft <- newVar ""
  remoteDraft <- newVar ""
  hlintDraft <- newVar False
  buildDraft <- newVar False
  siblingsDraft <- newVar False
  dryRunDraft <- newVar False
  scaleDraft <- newVar 0
  logSticky <- newVar True
  logPrevY <- newVar 0
  logWidest <- newVar (-1, 0, "")
  pure Vars {..}

data Snapshot = Snapshot
  { snapSelected :: !(Maybe Text)
  , snapSelecting :: !Bool
  , snapChecked :: !(Set Text)
  , snapSelectedJob :: !(Maybe Int)
  , snapLogOpen :: !Bool
  , snapBumpFor :: !(Maybe Text)
  , snapBumpChoice :: !Int
  , snapBumpCommit :: !Bool
  , snapPending :: !(Maybe Pending)
  , snapLoginOpen :: !Bool
  , snapLoginMode :: !Int
  , snapLoginUser :: !Text
  , snapLoginPass :: !Text
  , snapLoginToken :: !Text
  , snapLoginRemember :: !Bool
  , snapSettingsOpen :: !Bool
  , snapFormatDraft :: !Text
  , snapRemoteDraft :: !Text
  , snapHlintDraft :: !Bool
  , snapBuildDraft :: !Bool
  , snapSiblingsDraft :: !Bool
  , snapDryRunDraft :: !Bool
  , snapScaleDraft :: !Int
  , snapLogSticky :: !Bool
  , snapLogPrevY :: !Float
  , snapLogWidest :: !(Int, Int, Text)
  }

readSnapshot :: Vars -> IO Snapshot
readSnapshot Vars {..} = do
  snapSelected <- readVarIO selected
  snapSelecting <- readVarIO selecting
  snapChecked <- readVarIO checked
  snapSelectedJob <- readVarIO selectedJob
  snapLogOpen <- readVarIO logOpen
  snapBumpFor <- readVarIO bumpFor
  snapBumpChoice <- readVarIO bumpChoice
  snapBumpCommit <- readVarIO bumpCommit
  snapPending <- readVarIO pending
  snapLoginOpen <- readVarIO loginOpen
  snapLoginMode <- readVarIO loginMode
  snapLoginUser <- readVarIO loginUser
  snapLoginPass <- readVarIO loginPass
  snapLoginToken <- readVarIO loginToken
  snapLoginRemember <- readVarIO loginRemember
  snapSettingsOpen <- readVarIO settingsOpen
  snapFormatDraft <- readVarIO formatDraft
  snapRemoteDraft <- readVarIO remoteDraft
  snapHlintDraft <- readVarIO hlintDraft
  snapBuildDraft <- readVarIO buildDraft
  snapSiblingsDraft <- readVarIO siblingsDraft
  snapDryRunDraft <- readVarIO dryRunDraft
  snapScaleDraft <- readVarIO scaleDraft
  snapLogSticky <- readVarIO logSticky
  snapLogPrevY <- readVarIO logPrevY
  snapLogWidest <- readVarIO logWidest
  pure Snapshot {..}

data Frame = Frame
  { env :: Env
  , cache :: ViewCache
  , st :: AppState
  , vars :: Vars
  , snap :: Snapshot
  , repo :: Maybe Repo
  , packages :: [Package]
  , current :: Maybe Package
  -- ^ The selected package, or the first.
  , jobs :: [Job]
  , job :: Maybe Job
  -- ^ The job the log shows: the one picked, or the one running, or the newest.
  , now :: Double
  }

prepareFrame :: Env -> ViewCache -> AppState -> Vars -> IO Frame
prepareFrame env cache st vars = do
  t <- getMonotonicTime
  snap <- readSnapshot vars
  let repo = stRepo st
      packages = maybe [] repoPackages repo
      jobs = toList (stJobs st)
  pure
    Frame
      { current = case snapSelected snap >>= \n -> find ((== n) . pkgName) packages of
          Just p -> Just p
          Nothing -> listToMaybe packages
      , job = case snapSelectedJob snap >>= \i -> find ((== i) . jobId) jobs of
          Just j -> Just j
          Nothing -> case find ((== JobRunning) . jobStatus) jobs of
            Just j -> Just j
            Nothing -> listToMaybe (reverse jobs)
      , now = t
      , ..
      }

--------------------------------------------------------------------------------
-- The window

appView :: Env -> ViewCache -> NanoUI ()
appView env cache = do
  wake <- askWake
  liftIO (writeIORef (envWake env) wake)
  opened <- liftIO (readIORef (vcOpened cache))
  unless opened $ liftIO $ do
    writeIORef (vcOpened cache) True
    unless (null (vcInitialPath cache)) $ openRepo env (vcInitialPath cache)
  st <- liftIO (readState env)
  let vars = vcVars cache
  frame <- liftIO (prepareFrame env cache st vars)
  openLogOnFailure frame
  setSdlUiScale (stUiScale st)

  columnWith (fillW . fillH . gap 0 . tight) $ do
    header frame
    separator
    rowWith (fillW . fillH . gap 0 . tight) $ do
      surface (palWell palette) (palWell palette) 0 (fixedW listW . fillH . tight) $
        columnWith (fillW . fillH . gap 0 . tight) $ do
          packageList frame
          batchBar frame
      separator
      columnWith (fillW . fillH . gap 0 . tight) (releasePane frame)
    activity frame

  bumpDialog frame
  publishDialog frame
  loginDialog frame
  settingsDialog frame
  pollFolder frame
  keyboardShortcuts frame

listW :: Float
listW = 340

-- | Open the log on a job that failed, once: the failure is what to read.
openLogOnFailure :: Frame -> NanoUI ()
openLogOnFailure Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  seen <- liftIO (readIORef (vcFailSeen cache))
  let failed = [jobId j | j <- jobs, isFailure (jobStatus j)]
  case reverse failed of
    newest : _ | newest > seen -> do
      liftIO (writeIORef (vcFailSeen cache) newest >> writeIORef (vcAutoJob cache) (Just newest))
      put logOpen True
      put selectedJob (Just newest)
    _ -> do
      -- Once a newer step is under way, the log follows it again, unless the
      -- failed job was picked by hand.
      auto <- liftIO (readIORef (vcAutoJob cache))
      forM_ auto $ \a ->
        when (any (\j -> jobId j > a && not (jobFinished (jobStatus j))) jobs) $ do
          liftIO (writeIORef (vcAutoJob cache) Nothing)
          when (snapSelectedJob == Just a) (put selectedJob Nothing)
  where
    isFailure = \case
      JobFailed _ -> True
      _ -> False

--------------------------------------------------------------------------------
-- Header

-- | The repository's name and path, and what applies to all of it.
header :: Frame -> NanoUI ()
header frame@Frame {vars = Vars {..}, ..} =
  rowWith (fillW . fixedH 60 . padXY 20 0 . gap 12 . itemsCenter . tight) $ do
    -- Repo identity and any status share the flexible left half so long paths
    -- or error messages never push the right-hand actions off-screen.
    rowWith (fillW . minW 0 . gap 10 . itemsCenter . tight) $ do
      let hasStatus = isJust (stLoading st) || isJust (stError st) || stHackageLoading st
      case repo of
        Just r -> do
          labelWith (tight . fontSize sizeTitle . fontSemiBold . ink palText) (T.pack (takeFileName (repoRoot r)))
          let pathSizing = if hasStatus then maxW 260 else fillW . minW 0
          labelWith (pathSizing . singleLine . ellipsisMiddle . tight . fontSize sizeSmall . ink palQuiet) (T.pack (repoRoot r))
        Nothing -> labelWith (tight . fontSize sizeTitle . fontSemiBold . ink palText) "cabalist"
      case (stLoading st, stError st) of
        (Just msg, _) -> spinnerWith id 14 >> labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink palQuiet) msg
        (_, Just err) -> labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink palCoral) err
        _ -> when (stHackageLoading st) $ spinnerWith id 14 >> small palQuiet "Asking Hackage"
    forM_ (stLoginError st) $ \e ->
      labelWith (maxW 220 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink palCoral) e
    when (stDryRun st) $ small palAmber "Dry run"
    styled quiet $ do
      whenM (compactButton "Open…") (askFolder frame)
      disabledWhen (isNothing repo || isJust (stLoading st)) $
        whenM (compactButton "Refresh") (liftIO (refresh frame))
      whenM (compactButton (loginLabel st)) $ do
        -- Show the login in use, as saved or as typed earlier.
        case stCredentials st of
          UserPassword u pw -> put loginMode 1 >> put loginUser u >> put loginPass pw
          ApiToken tok -> put loginMode 2 >> put loginToken tok
          FromCabalConfig -> put loginMode 0
        put loginRemember (stLoginSaved st)
        put loginOpen True
      whenM (compactButton "Settings") $ do
        forM_ repo $ \r -> do
          put formatDraft (cfgTagFormat (repoConfig r))
          put remoteDraft (cfgRemote (repoConfig r))
        put hlintDraft (optHlint (stOptions st))
        put buildDraft (optBuild (stOptions st))
        put siblingsDraft (optSiblings (stOptions st))
        put dryRunDraft (stDryRun st)
        put scaleDraft (fromMaybe 0 (findIndex ((== stUiScale st) . fst) uiScales))
        put settingsOpen True

loginLabel :: AppState -> Text
loginLabel st = case (stCredentials st, stCabalLogin st) of
  (UserPassword u _, _) -> "Hackage: " <> u
  (ApiToken _, _) -> "Hackage: token"
  (FromCabalConfig, Just _) -> "Hackage: cabal config"
  (FromCabalConfig, Nothing) -> "Log in to Hackage"

askFolder :: Frame -> NanoUI ()
askFolder Frame {..} = do
  did <- askOpenFolderDialog defaultFileDialogOptions
  liftIO (writeIORef (vcFolderDialog cache) (Just did))

-- | Read the repository and Hackage again.
refresh :: Frame -> IO ()
refresh Frame {..} = forM_ repo $ \r -> openRepo env (repoRoot r)

pollFolder :: Frame -> NanoUI ()
pollFolder Frame {..} = do
  asked <- liftIO (readIORef (vcFolderDialog cache))
  forM_ asked $ \did ->
    pollFileDialogUi did >>= \case
      FileDialogPending -> pure ()
      FileDialogSelected (path : _) -> liftIO (writeIORef (vcFolderDialog cache) Nothing >> openRepo env path)
      _ -> liftIO (writeIORef (vcFolderDialog cache) Nothing)

--------------------------------------------------------------------------------
-- Package list

packageList :: Frame -> NanoUI ()
packageList frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} =
  columnWith (fillW . fillH . gap 0 . tight) $ do
    rowWith (fillW . fixedH 44 . padXY 16 0 . gap 4 . itemsCenter . tight) $
      if snapSelecting
        then styled quiet $ do
          whenM (compactButton "Select unreleased") (put checked (Set.fromList (map pkgName unreleased)))
          flex
          whenM (compactButton "Done") (put selecting False >> put checked Set.empty)
        else do
          labelWith (tight . fontTabular . ink palMuted) (countOf (length packages) "package")
          flex
          styled quiet $ unless (null packages) $ whenM (compactButton "Select") (put selecting True)
    ((), listResp) <- scrollWith' (fillW . fillH . tight) $
      columnWith (fillW . gap 0 . tight) $
        forM_ packages $ \p -> withKey (pkgName p) (packageRow frame p)
    liftIO (writeIORef (vcListWid cache) (Just (respId listResp)))
  where
    -- Packages with a version to release, not waiting on a bump.
    unreleased = [p | p <- packages, Just s <- [repo >>= \r -> repoStage r p], s `elem` [StageReadyToTag, StageTagged, StageCandidate, StageUploaded]]

packageRow :: Frame -> Package -> NanoUI ()
packageRow Frame {vars = Vars {..}, snap = Snapshot {..}, ..} p =
  rowWith (fillW . fixedH 52 . gap 0 . itemsCenter . tight) $ do
    when snapSelecting $ do
      spacerW 12
      let isChecked = pkgName p `Set.member` snapChecked
      ((), ticked) <- withValue isChecked (checkboxWith tight "")
      when (ticked /= isChecked) $
        put checked (if ticked then Set.insert (pkgName p) snapChecked else Set.delete (pkgName p) snapChecked)
    clicked <- listRow isSelected (pkgName p) (showVersion (pkgVersion p)) note'
    when clicked $ put selected (Just (pkgName p)) >> put moreOpen False
  where
    isSelected = fmap pkgName current == Just (pkgName p)
    note' = case repo >>= \r -> repoStage r p of
      Nothing -> Nothing
      Just s -> Just (stageLabel s, stageColour s)

-- | The colour a stage is reported in: quiet once released, amber while the
-- release waits on the version, lavender while it is under way.
stageColour :: Stage -> Color
stageColour = \case
  StageReleased -> palQuiet palette
  StageNeedsBump -> palAmber palette
  StageCommitBump -> palAmber palette
  _ -> palPurpleInk palette

-- | A clickable row: the name and version, and under them the state in a
-- few words after a dot of its colour. Drawn as one widget, so a click
-- anywhere on it selects it.
listRow :: Bool -> Text -> Text -> Maybe (Text, Color) -> NanoUI Bool
listRow isSelected title version note' = do
  let noteText = maybe "" fst note'
      noteColour = maybe (palQuiet palette) snd note'
  (resp, ()) <-
    customWidget
      defaultCustomWidgetSpec
        { widgetLayout = fillW . fixedH 52
        , widgetContent = drawKey (T.intercalate "\0" [title, version, noteText]) [noteColour] [if isSelected then 1 else 0]
        , widgetDraw = \dc r -> runCanvasFor dc $ do
            let fm = cdcFont dc
                bg
                  | isSelected = palSelect palette
                  | cdcPressed dc = palPressed palette
                  | cdcHovered dc = palRaised palette
                  | otherwise = palWell palette
                x0 = rectX r + 16
                y1 = rectY r + 17
                y2 = rectY r + 36
                padR = 12
                availW = max 24 (rectW r - 16 - padR)
                verW = if T.null version then 0 else lineWidth fm version + 8
                titleAvail = max 24 (availW - verW)
                noteAvail = max 24 (availW - 12)
            drawRect r bg
            when isSelected $ drawRect (Rect (rectX r) (rectY r) 3 (rectH r)) (palPurpleInk palette)
            drawTextClipped (Rect x0 (y1 - 12) titleAvail 24) AlignStart AlignMiddle title (palText palette)
            unless (T.null version) $
              drawTextWith defaultTextFont {textFontTabular = True} (V2 (x0 + min (lineWidth fm title) titleAvail + 8) y1) AlignStart AlignMiddle version (palQuiet palette)
            unless (T.null noteText) $ do
              drawCircle (V2 (x0 + 3) y2) 3 noteColour
              drawTextClipped (Rect (x0 + 12) (y2 - 12) noteAvail 24) AlignStart AlignMiddle noteText (palQuiet palette)
        , widgetCursor = Just (\_ _ _ -> UiCursorPointer)
        }
  pure (respClicked resp)

-- | Steps for every ticked package at once, in dependency order.
batchBar :: Frame -> NanoUI ()
batchBar Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  let ticked = [p | p <- packages, pkgName p `Set.member` snapChecked]
      ordered = releaseOrder packages ticked
      queue action = liftIO (enqueue env False [(p, action) | p <- ordered])
  when (snapSelecting && not (null ticked)) $ do
    separator
    columnWith (fillW . padXY 16 14 . gap 10 . tight) $ do
      labelWith (tight . fillW . fontTabular . ink palMuted) (countOf (length ticked) "package" <> ", dependencies first:")
      labelWith (tight . fillW . fontSize sizeSmall . ink palQuiet) (T.intercalate ", " (map pkgName ordered))
      rowWith (fillW . gap 8 . itemsCenter . tight) $ do
        whenM (compactButton "Tag and build") (queue ActTagDist)
        whenM (compactButton "Upload candidates") (queue ActUpload)
      styled primary $
        whenM (compactButton ("Publish " <> countOf (length ordered) "package" <> "…")) $
          put pending (Just (Pending ("Publish " <> countOf (length ordered) "package") [(p, ActPublish) | p <- ordered]))

--------------------------------------------------------------------------------
-- Release pane

releasePane :: Frame -> NanoUI ()
releasePane frame@Frame {..} =
  case (repo, current) of
    (Just r, Just p) ->
      scrollWith (fillW . fillH . tight) $
        columnWith (fillW . padXY 40 32 . gap 0 . tight) $
          packageRelease frame r p (repoStatusOf r p)
    (Nothing, _) -> emptyState frame
    (Just _, Nothing) ->
      columnWith (fillW . padXY 40 32 . gap 8 . tight) $ do
        labelWith (tight . fontSize sizeTitle . fontSemiBold . ink palText) "No packages here"
        labelWith (tight . fillW . ink palMuted) "cabalist lists every .cabal file git knows about. This repository has none."

emptyState :: Frame -> NanoUI ()
emptyState frame =
  columnWith (fillW . padXY 40 32 . gap 12 . tight) $ do
    labelWith (tight . fontSize sizeTitle . fontSemiBold . ink palText) "Open a repository"
    labelWith (tight . fillW . ink palMuted) "Every Cabal package in it is listed, including those in subdirectories."
    spacerH 4
    whenM (styled primary (actionButton "Open…")) (askFolder frame)

packageRelease :: Frame -> Repo -> Package -> Maybe PkgStatus -> NanoUI ()
packageRelease frame@Frame {vars = Vars {..}} r p mStatus = do
  rowWith (fillW . gap 12 . itemsBaseline . tight) $ do
    labelWith (tight . fontSize sizeDisplay . fontSemiBold . ink palText) (pkgName p)
    labelWith (tight . fontSize sizeTitle . fontTabular . ink palQuiet) (showVersion (pkgVersion p))
  unless (T.null (pkgSynopsis p)) $ do
    spacerH 4
    labelWith (tight . fillW . ink palMuted) (pkgSynopsis p)
  forM_ mStatus (hackageLinks p)
  spacerH 28
  case mStatus of
    Nothing -> rowWith (tight . gap 8 . itemsCenter) $ spinnerWith id 16 >> small palQuiet "Reading the repository"
    Just s -> do
      let next = stage p s
          (at, colour) = trackPosition next
          steps = trackSteps frame p next
      clicked <- releaseTrack [Stop name (fst <$> step) | (name, step) <- zip trackNames steps] at colour
      forM_ (clicked >>= atStop steps) snd
      spacerH 16
      labelWith (tight . fillW . ink palText) (hint next s)
      spacerH 18
      actions frame p s next
      let notes = warnings p s <> unreleasedDependencies r p
      unless (null notes) $ do
        spacerH 20
        calloutToneWith Warning (fillW . maxW 720 . padXY 14 10) $
          columnWith (fillW . gap 6 . tight) $
            forM_ (zip [0 :: Int ..] notes) $ \(i, w) -> withKey i $
              labelWith (tight . fillW . ink palAmber) w
      spacerH 28
      collapsingWith (fillW . maxW 720) "Details" detailsOpen (facts r p s)

-- | Where a stage sits on the track, and the colour of that stop. Past the
-- last stop, the whole track is done.
trackPosition :: Stage -> (Int, Color)
trackPosition = \case
  StageNeedsBump -> (0, palAmber palette)
  StageCommitBump -> (0, palAmber palette)
  StageReadyToTag -> (1, palPurpleInk palette)
  StageTagged -> (1, palPurpleInk palette)
  StageCandidate -> (2, palPurpleInk palette)
  StageUploaded -> (3, palPurpleInk palette)
  StageReleased -> (4, palSage palette)

trackNames :: [Text]
trackNames = ["Version", "Tag", "Candidate", "Published"]

-- | What each stop on the track does when it is clicked, named as its button
-- or the log would name it. The stop the release is at takes the next step;
-- a stop behind it makes its result over again, which is how a release goes
-- back: the tag is local until the version is published, so it and its
-- tarball can be replaced until then, and a candidate already on Hackage
-- cannot be taken back but can be republished over. A stop with nothing to
-- do from here is dead, as are all of them while the package is busy.
trackSteps :: Frame -> Package -> Stage -> [Maybe (Text, NanoUI ())]
trackSteps frame@Frame {vars = Vars {..}, ..} p next
  | isJust (busyWith frame p) = map (const Nothing) trackNames
  | otherwise = [version, tag, candidate, published]
  where
    queue force action = liftIO (enqueue env force [(p, action)])
    version = case next of
      StageCommitBump -> Just ("Commit version bump", queue False ActCommitBump)
      _ -> Just ("Bump version…", put bumpFor (Just (pkgName p)))
    tag = case next of
      StageReadyToTag -> Just ("Tag and build", queue False ActTagDist)
      StageTagged -> Just ("Build tarball", queue False ActTagDist)
      StageCandidate -> replaceTag
      StageUploaded -> replaceTag
      _ -> Nothing
    replaceTag = Just (replaceTagLabel, queue True ActTagDist)
    candidate = case next of
      StageCandidate -> Just ("Upload candidate", queue False ActUpload)
      StageUploaded -> Just ("Republish candidate", queue True ActUpload)
      _ -> Nothing
    published = case next of
      StageCandidate -> Just ("Publish now…", askPublish)
      StageUploaded -> Just ("Publish…", askPublish)
      _ -> Nothing
    askPublish = put pending (Just (Pending ("Publish " <> pkgId p) [(p, ActPublish)]))

-- | Moving the tag to HEAD and making the tarball again over the old one, as
-- hkgr's @dist --force@ does.
replaceTagLabel :: Text
replaceTagLabel = "Replace the tag and tarball"

-- | One stop's step, for a stop that is on the track.
atStop :: [Maybe a] -> Int -> Maybe a
atStop steps i = join (listToMaybe (drop i steps))

-- | The job in hand for a package, if it has one.
busyWith :: Frame -> Package -> Maybe Job
busyWith Frame {jobs = js} p =
  find (\j -> pkgName (jobPackage j) == pkgName p && not (jobFinished (jobStatus j))) js

-- | What the release is waiting for, with what is known about it.
hint :: Stage -> PkgStatus -> Text
hint next s = case next of
  StageReleased
    | Just t <- psReleasedAt s -> "Released " <> T.takeWhile (/= 'T') t <> ". Nothing in the package has changed since."
  StageNeedsBump
    | newer -> countOf (length (psUntagged s)) "commit" <> " changed the package since this version was released. Bump the version to release again."
  StageCandidate
    | newer -> "The tarball was built before the latest commits. Replace the tag and tarball to include them, or upload it as it is."
  StageUploaded
    | newer -> "The candidate on Hackage predates the latest commits. Republish it to include them, or publish it as it is."
  _ -> stageHint next
  where
    newer = not (null (psUntagged s))

-- | Links to what Hackage has of the package: the candidate while one is up
-- and unpublished, and this version once it is released, or else the
-- package's page if Hackage has any version of it.
hackageLinks :: Package -> PkgStatus -> NanoUI ()
hackageLinks p s =
  unless (null links) $ do
    spacerH 8
    clicked <-
      richTextWith (tight . fillW . fontSize sizeSmall) $
        concat
          [ [inlineWith (ink palQuiet) (name <> "  "), hyperlink url (T.drop (T.length "https://") url), "      "]
          | (name, url) <- links
          ]
    forM_ clicked (liftIO . openUrl)
  where
    published = isPublished p s
    links =
      [("Candidate", candidateUrl (pkgId p)) | psCandidateUploaded s, not published]
        <> [("Released", packageUrl (pkgId p)) | published]
        <> [("On Hackage", packageUrl (pkgName p)) | not published, onHackage]
    onHackage = case psHackage s of
      HackageVersions normal deprecated -> not (null (normal <> deprecated))
      _ -> False

unreleasedDependencies :: Repo -> Package -> [Text]
unreleasedDependencies r p =
  [ "Depends on " <> T.intercalate " and " deps <> ", which Hackage doesn't have yet. Release " <> (if length deps == 1 then "it" else "them") <> " first, or select them all and release them together."
  | not (null deps)
  ]
  where
    deps =
      [ pkgName q
      | q <- internalDeps (repoPackages r) p
      , Map.lookup (pkgName q) (repoHackage r) == Just HackageAbsent
      ]

-- | The next step as the one filled button, what else fits this moment
-- beside it, and everything else in a menu. Each is a stop on the track: the
-- stop the release is at, and the one other stop worth a button of its own.
actions :: Frame -> Package -> PkgStatus -> Stage -> NanoUI ()
actions frame p s next =
  rowWith (fillW . gap 10 . itemsCenter . tight) $ do
    case busyWith frame p of
      Just j -> do
        spinnerWith id 18
        labelWith (tight . ink palMuted) (actionLabel (jobAction j) <> (if jobStatus j == JobQueued then ", waiting" else ""))
      Nothing -> do
        forM_ (atStop steps (fst (trackPosition next))) $ \(txt, go) -> whenM (styled primary (actionButton txt)) go
        styled quiet $ forM_ beside $ \(txt, go) -> whenM (actionButton txt) go
    moreMenu frame p s next
  where
    steps = trackSteps frame p next
    -- Publishing without waiting on a candidate, and replacing a candidate
    -- that is up: the stop beside the one in hand, both ways.
    beside = case next of
      StageCandidate -> atStop steps 3
      StageUploaded -> atStop steps 2
      _ -> Nothing

-- | Everything a release can need that is not its next step.
moreMenu :: Frame -> Package -> PkgStatus -> Stage -> NanoUI ()
moreMenu Frame {vars = Vars {..}, ..} p s next = do
  btn <- styled quiet (actionButton' "More")
  when (respClicked btn) (modifyVar moreOpen not)
  let cfg = (defaultPopupConfig (AnchorRect (respRect btn))) {popupPlacement = PlacementBelow, popupOffset = 4}
  (popupResp, chosen) <- popup' moreOpen cfg $
    columnWith (tight . gap 0 . minW 240) $ do
      picks <-
        sequence
          [ item True "Check package" (queue ActCheck)
          , item (next /= StageNeedsBump) "Bump version…" (put bumpFor (Just (pkgName p)))
          , item (psTarball s) "Rebuild from tarball" (queue ActBuild)
          , item (psTarball s && pkgHasDocs p) "Upload candidate docs" (queue ActUploadDocs)
          , item (psTarball s && pkgHasDocs p) "Publish docs…" (put pending (Just (Pending ("Publish documentation for " <> pkgId p) [(p, ActPublishDocs)])))
          ]
      menuSeparator
      -- The whole way back, which no stop on the track offers: the tag and
      -- the tarball go and nothing takes their place. A candidate on Hackage
      -- cannot be taken back, and a published version keeps its tag for good.
      back <- sequence [item canUntag (actionLabel ActUntag) (queue ActUntag)]
      menuSeparator
      web <-
        sequence
          [ item True "View candidate on Hackage" (liftIO (openUrl (candidateUrl (pkgId p))))
          , item True "View package on Hackage" (liftIO (openUrl (packageUrl (pkgName p))))
          ]
      pure (listToMaybe [go | Just go <- picks <> back <> web])
  forM_ (join chosen) $ \go -> put moreOpen False >> go
  when (respClicked popupResp) (put moreOpen False)
  where
    queue action = liftIO (enqueue env False [(p, action)])
    canUntag =
      (isJust (psTagCommit s) || psTarball s)
        && not (psCandidateUploaded s)
        && not (isPublished p s)
    item enabled txt go
      | enabled = (\c -> if c then Just go else Nothing) <$> menuItem txt
      | otherwise = Nothing <$ menuItemDisabled txt

-- | The particulars, for when the summary is not enough.
facts :: Repo -> Package -> PkgStatus -> NanoUI ()
facts r p s =
  columnWith (fillW . gap 0 . tight) $ do
    pathField "Directory" (displayDir (pkgDir p))
    field "Tag" $ case psTagCommit s of
      Nothing -> psTag s <> ", not made yet"
      Just c
        | psTagOnHead s -> psTag s <> " at HEAD (" <> T.take 8 c <> ")"
        | otherwise -> psTag s <> " at " <> T.take 8 c
    field "Previous release" $ case psPrevRelease s of
      Nothing -> "None tagged"
      Just (v, t) -> showVersion v <> ", tagged " <> t <> ", " <> countOf (psChangesSincePrev s) "commit" <> " ago"
    field "Hackage" $ case psHackage s of
      HackageUnknown -> "Asking"
      HackageUnreachable e -> "Couldn't reach it: " <> e
      HackageAbsent -> "Doesn't have this package"
      info@(HackageVersions normal _) ->
        maybe "No versions" (("Latest is " <>) . showVersion) (latestVersion info) <> ", of " <> countOf (length normal) "release"
    pathField "Tarball" $
      if psTarball s
        then T.replace "\\" "/" (T.pack (".cabalist" </> T.unpack (pkgId p) <> ".tar.gz"))
        else "Not built"
    field "Changelog" $ case psChangelog s of
      Nothing -> "None"
      Just f -> T.pack f <> (if psChangelogHasEntry s then "" else ", no entry for " <> showVersion (pkgVersion p))
    let deps = map pkgName (internalDeps (repoPackages r) p)
    unless (null deps) $ field "Depends on" (T.intercalate ", " deps)
  where
    fieldWith ellip title value = rowWith (fillW . fixedH 28 . gap 0 . itemsCenter . tight) $ do
      labelWith (tight . fixedW 160 . ink palQuiet) title
      labelWith (fillW . singleLine . ellip . tight . ink palMuted) value
    field = fieldWith ellipsisEnd
    pathField = fieldWith ellipsisMiddle

displayDir :: FilePath -> Text
displayDir d = if d == "." then "The repository root" else T.replace "\\" "/" (T.pack d)

--------------------------------------------------------------------------------
-- Activity and the log

-- | One line on the work in hand, or on the last piece of work, and the log
-- under it when open. Nothing shows until something has run.
activity :: Frame -> NanoUI ()
activity frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} =
  unless (null jobs) $ do
    separator
    surface (palRaised palette) (palRaised palette) 0 (fillW . tight) $
      rowWith (fillW . fixedH 44 . padXY 20 0 . gap 10 . itemsCenter . tight) $ do
        rowWith (fillW . minW 0 . gap 10 . itemsCenter . tight) $ do
          case running of
            Just j -> do
              spinnerWith id 16
              labelWith (maxW 420 . singleLine . ellipsisEnd . tight . ink palText) (describe j)
              labelWith (tight . fontSize sizeSmall . fontTabular . ink palQuiet) (elapsed (maybe 0 (now -) (jobStarted j)))
            Nothing -> forM_ (listToMaybe (reverse jobs)) $ \j -> do
              jobMark (jobStatus j)
              labelWith (maxW 420 . singleLine . ellipsisEnd . tight . ink palText) (describe j)
              labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . fontTabular . ink palQuiet) (outcome now j)
          unless (waiting == 0) $ labelWith (tight . fontSize sizeSmall . fontTabular . ink palQuiet) (tshow waiting <> " more waiting")
        styled quiet $ do
          when (isJust running || waiting > 0) $
            whenM (compactButton "Stop all") (liftIO (cancelAll env))
          whenM (compactButton (if snapLogOpen then "Hide log" else "Show log")) (put logOpen (not snapLogOpen))
    when snapLogOpen $ do
      separator
      rowWith (fillW . fixedH 300 . gap 0 . tight) $ do
        jobList frame
        separator
        logView frame
  where
    running = find ((== JobRunning) . jobStatus) jobs
    waiting = length (filter ((== JobQueued) . jobStatus) jobs)

describe :: Job -> Text
describe j = jobName j <> " " <> pkgId (jobPackage j)

-- | A step's name, as the stop that started it said: forcing replaces the
-- tag and its tarball, and a forced upload republishes the candidate over it.
jobName :: Job -> Text
jobName j
  | jobAction j == ActTagDist && optForce (jobOptions j) = replaceTagLabel
  | jobAction j == ActUpload && optForce (jobOptions j) = "Republish candidate"
  | otherwise = actionLabel (jobAction j)

outcome :: Double -> Job -> Text
outcome t j = case jobStatus j of
  JobQueued -> "waiting"
  JobRunning -> elapsed (maybe 0 (t -) (jobStarted j))
  JobSucceeded -> "done in " <> elapsed (fromMaybe 0 ((-) <$> jobFinishedAt j <*> jobStarted j))
  JobFailed msg -> "failed: " <> msg
  JobCancelled msg -> T.toLower msg

elapsed :: Double -> Text
elapsed secs =
  let s = round secs :: Int
   in if s < 60 then tshow s <> "s" else tshow (s `div` 60) <> "m " <> tshow (s `mod` 60) <> "s"

jobMark :: JobStatus -> NanoUI ()
jobMark = \case
  JobQueued -> icon 10 (palQuiet palette) iconDot
  JobRunning -> spinnerWith id 14
  JobSucceeded -> icon 16 (palSage palette) iconCheck
  JobFailed _ -> icon 16 (palCoral palette) iconCross
  JobCancelled _ -> icon 16 (palQuiet palette) iconCross

jobList :: Frame -> NanoUI ()
jobList Frame {vars = Vars {..}, ..} =
  surface (palWell palette) (palWell palette) 0 (fixedW listW . fillH . tight) $
    columnWith (fillW . fillH . gap 0 . tight) $ do
      rowWith (fillW . fixedH 40 . padXY 16 0 . itemsCenter . tight) $ do
        labelWith (tight . fontTabular . ink palMuted) (countOf (length jobs) "step")
        flex
        styled quiet $ disabledWhen (not (any (jobFinished . jobStatus) jobs)) $
          whenM (compactButton "Clear finished") (liftIO (clearFinished env))
      scrollWith (fillW . fillH . tight) $
        columnWith (fillW . gap 0 . tight) $
          forM_ (reverse jobs) $ \j -> withKey (jobId j) $
            rowWith (fillW . fixedH 52 . gap 0 . itemsCenter . tight) $ do
              clicked <- listRow (Just (jobId j) == fmap jobId job) (describeShort j) "" (Just (outcome now j, markColour (jobStatus j)))
              when clicked $ liftIO (writeIORef (vcAutoJob cache) Nothing) >> put selectedJob (Just (jobId j))
              unless (jobFinished (jobStatus j)) $
                styled quiet $ whenM (compactButton (if jobStatus j == JobRunning then "Stop" else "Skip")) (liftIO (cancelJob env (jobId j)))
              spacerW 8
  where
    describeShort j = jobName j <> ", " <> pkgName (jobPackage j)
    markColour = \case
      JobSucceeded -> palSage palette
      JobFailed _ -> palCoral palette
      JobRunning -> palPurpleInk palette
      _ -> palQuiet palette

-- | The chosen job's output. It follows new lines until scrolled up, and
-- only the lines in view are laid out, so a long cabal build stays cheap.
logView :: Frame -> NanoUI ()
logView Frame {vars = Vars {..}, snap = Snapshot {..}, ..} =
  columnWith (fillW . fillH . gap 0 . tight) $ do
    rowWith (fillW . fixedH 40 . padXY 16 0 . gap 8 . itemsCenter . tight) $ do
      labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . ink palMuted) (maybe "" describe job)
      forM_ job $ \j -> styled quiet $ do
        unless snapLogSticky $ whenM (compactButton "Follow") (put logSticky True)
        whenM (compactButton "Copy") $ void (setClipboard (T.unlines (toList (jobLog j))))
    separator
    let logLines = maybe Seq.empty jobLog job
        n = Seq.length logLines
        jid = maybe (-1) jobId job
        (seenJob, seen, widest0) = snapLogWidest
        widest
          | seenJob == jid && seen <= n = foldl' longer widest0 (Seq.drop seen logLines)
          | otherwise = foldl' longer "" logLines
    when ((seenJob, seen, widest0) /= (jid, n, widest)) (put logWidest (jid, n, widest))
    -- Only the lines in view are laid out, so the content takes its width
    -- from the longest line of the whole log: otherwise the horizontal
    -- scrollbar would come and go with the lines on screen.
    fmMono <- resolveFontUi sizeSmall WeightNormal FontStyleNormal FontMono
    widestW <- lineWidthUi fmMono widest
    mLogWid <- liftIO (readIORef (vcLogWid cache))
    metrics <- maybe (pure Nothing) getScrollMetrics mLogWid
    let offset = maybe (V2 0 0) scrollOffset metrics
        -- The viewport is clear of the horizontal scrollbar when there is one,
        -- so only the column's own padding goes under the last line.
        viewH = maybe 200 (rectH . scrollViewport) metrics
        totalH = fromIntegral n * logRowH + 12
        maxOff = max 0 (totalH - viewH)
        curY = v2Y offset
        userScrolled = abs (curY - snapLogPrevY) > 0.5
        atBottom = maxOff <= 0 || curY >= maxOff - 8
        sticky = if userScrolled then atBottom else snapLogSticky
        targetY = if sticky then maxOff else min maxOff curY
    forM_ mLogWid $ \w ->
      when (abs (targetY - curY) > 0.5) $ setScrollOffset w (V2 (v2X offset) targetY)
    when (sticky /= snapLogSticky) (put logSticky sticky)
    when (abs (targetY - snapLogPrevY) > 0.5) (put logPrevY targetY)
    let firstVis = max 0 (floor (targetY / logRowH) - 2)
        lastVis = min (n - 1) (ceiling ((targetY + viewH) / logRowH) + 2)
    ((), logResp) <- withKey ("log" :: Text) $ scroll2DWith' (fillW . fillH) $
      columnWith (padXY 16 6 . gap 0 . tight . minW (max 900 (widestW + 32))) $ do
        when (firstVis > 0) $ spacerH (fromIntegral firstVis * logRowH)
        forM_ [firstVis .. lastVis] $ \i -> forM_ (Seq.lookup i logLines) $ \l ->
          withKey i $ rowWith (tight . fixedH logRowH . itemsCenter) $
            labelWith (tight . fontMono . fontSize sizeSmall . fontColor (lineColour l)) (if T.null l then " " else expandTabs l)
        when (lastVis < n - 1) $ spacerH (fromIntegral (n - 1 - lastVis) * logRowH)
    liftIO (writeIORef (vcLogWid cache) (Just (respId logResp)))
  where
    logRowH = 20
    expandTabs = T.replace "\t" "    "
    longer w l = let l' = expandTabs l in if T.length l' > T.length w then l' else w

-- | Commands stand out from their output; failures and warnings are coloured.
lineColour :: Text -> Color
lineColour l
  | "$ " `T.isPrefixOf` l = palText palette
  | "✓" `T.isPrefixOf` l = palSage palette
  | "✗" `T.isPrefixOf` l || "cabalist:" `T.isPrefixOf` l = palCoral palette
  | "error" `T.isInfixOf` low = palCoral palette
  | "warning" `T.isInfixOf` low = palAmber palette
  | otherwise = palMuted palette
  where
    low = T.toLower l

--------------------------------------------------------------------------------
-- Dialogs

-- | A modal dialog, open while it has a subject. Returns the subject and what
-- the body chose, if it chose anything this frame.
dialogFor :: Maybe s -> (s -> Text) -> NanoUI () -> (s -> NanoUI (Maybe c)) -> NanoUI (Maybe (s, c))
dialogFor subject title close body = do
  let wasOpen = isJust subject
  ((resp, chosen), stillOpen) <- withValue wasOpen $ \open ->
    modal' open (maybe "" title subject) $
      for subject $ \s -> fmap (s,) <$> body s
  when (wasOpen && (not stillOpen || respClicked resp)) close
  pure (join (join chosen))

dialogBody :: Layout -> Layout
dialogBody = padAll 0

data Choice = ChoiceCancel | ChoiceOk

buttonsRow :: Text -> (Theme -> Theme) -> Bool -> NanoUI (Maybe Choice)
buttonsRow okText okStyle okDisabled =
  rowWith (fillW . gap 8 . itemsCenter . justifyEnd . tight) $ do
    cancel <- styled quiet (actionButton "Cancel")
    ok <- disabledWhen okDisabled (styled okStyle (actionButton okText))
    pure (listToMaybe [c | (True, c) <- [(cancel, ChoiceCancel), (ok, ChoiceOk)]])

note :: Text -> NanoUI ()
note = labelWith (tight . fillW . fontSize sizeSmall . ink palQuiet)

bumpDialog :: Frame -> NanoUI ()
bumpDialog Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  let subject = snapBumpFor >>= \n -> find ((== n) . pkgName) packages
  chosen <- dialogFor subject (\p -> "Bump " <> pkgName p) (put bumpFor Nothing) $ \p ->
    columnWith (gap 14 . minW 480 . dialogBody) $ do
      labelWith (tight . fontTabular . ink palMuted) ("The version is " <> showVersion (pkgVersion p) <> ". Bump it to")
      let bumps = [minBound .. maxBound] :: [Bump]
          optionText b = showVersion (bumpVersion b (pkgVersion p)) <> "   " <> T.toLower (T.takeWhile (/= ' ') (bumpLabel b)) <> " change"
      radio (map optionText bumps) bumpChoice
      checkbox "Commit the .cabal file and changelog" bumpCommit
      note "The changelog gets an entry for the new version."
      separator
      buttonsRow "Bump version" primary False
  forM_ chosen $ \(p, c) -> do
    case c of
      ChoiceOk -> liftIO (enqueue env False [(p, ActBump (toEnum (max 0 (min 3 snapBumpChoice))) snapBumpCommit)])
      ChoiceCancel -> pure ()
    put bumpFor Nothing

publishDialog :: Frame -> NanoUI ()
publishDialog Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  chosen <- dialogFor snapPending pendingTitle (put pending Nothing) $ \pd ->
    columnWith (gap 14 . minW 520 . dialogBody) $ do
      labelWith (tight . fillW . ink palMuted) $
        if stDryRun st
          then "Dry run: the steps run, but nothing is pushed or uploaded."
          else "Hackage keeps every release, so this can't be undone."
      columnWith (gap 6 . tight) $
        forM_ (zip [0 :: Int ..] (pendingSteps pd)) $ \(i, (p, a)) -> withKey i $
          labelWith (tight . ink palText) (actionLabel a <> " " <> pkgId p <> tagOf p)
      unless (stDryRun st) $
        note ("Each tag is pushed to " <> remote <> " first.")
      when (isNothing (stCabalLogin st) && stCredentials st == FromCabalConfig && not (stDryRun st)) $
        calloutToneWith Warning (fillW . padXY 12 8) $
          labelWith (tight . fillW . ink palAmber) "cabal has no Hackage login. Log in first."
      separator
      buttonsRow (pendingTitle pd) primary False
  forM_ chosen $ \(pd, c) -> do
    case c of
      ChoiceOk -> liftIO (enqueue env False (pendingSteps pd))
      ChoiceCancel -> pure ()
    put pending Nothing
  where
    remote = maybe "origin" (cfgRemote . repoConfig) repo
    tagOf p = maybe "" (\r -> ", tagged " <> renderTag (cfgTagFormat (repoConfig r)) p) repo

loginDialog :: Frame -> NanoUI ()
loginDialog Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  chosen <- dialogFor (if snapLoginOpen then Just () else Nothing) (const "Log in to Hackage") (put loginOpen False) $ \() ->
    columnWith (gap 14 . minW 480 . dialogBody) $ do
      let fromConfig = case stCabalLogin st of
            Just kind -> "Use cabal's config (it has " <> kind <> ")"
            Nothing -> "Use cabal's config (it has no login)"
      radio [fromConfig, "Username and password", "API token"] loginMode
      scope $ case snapLoginMode of
        1 -> do
          textInputConfigured defaultTextInputConfig {ticPlaceholder = "Username", ticLayout = fillW} loginUser
          textInputConfigured defaultTextInputConfig {ticPlaceholder = "Password", ticPassword = True, ticLayout = fillW} loginPass
        2 ->
          textInputConfigured defaultTextInputConfig {ticPlaceholder = "API token", ticPassword = True, ticLayout = fillW} loginToken
        _ -> pure ()
      let keyring = envKeyring env
      when (keyring && snapLoginMode /= 0) $
        checkbox ("Remember it in " <> keyringName) loginRemember
      note $
        if
          | keyring && snapLoginMode /= 0 && snapLoginRemember -> "Saved in " <> keyringName <> ", for the next time cabalist starts."
          | keyring && stLoginSaved st -> "The login saved in " <> keyringName <> " will be removed."
          | snapLoginMode == 0 -> "cabal reads its config for each upload."
          | otherwise -> "Kept in memory until cabalist closes."
      separator
      buttonsRow "Use this login" primary (not complete)
  forM_ chosen $ \((), c) -> do
    case c of
      ChoiceOk -> liftIO (setCredentials env creds snapLoginRemember)
      ChoiceCancel -> pure ()
    put loginOpen False
  where
    creds = case snapLoginMode of
      1 -> UserPassword (T.strip snapLoginUser) snapLoginPass
      2 -> ApiToken (T.strip snapLoginToken)
      _ -> FromCabalConfig
    complete = case creds of
      UserPassword u pw -> not (T.null u) && not (T.null pw)
      ApiToken t -> not (T.null t)
      FromCabalConfig -> True

settingsDialog :: Frame -> NanoUI ()
settingsDialog Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  chosen <- dialogFor (if snapSettingsOpen then Just () else Nothing) (const "Settings") (put settingsOpen False) $ \() ->
    columnWith (gap 18 . minW 540 . dialogBody) $ do
      forM_ repo $ \r -> section "Tags" $ do
        rowWith (fillW . gap 8 . itemsCenter . tight) $ do
          textInputConfigured defaultTextInputConfig {ticLayout = fixedH 34 . fillW} formatDraft
          let presetIx = fromMaybe 0 (findIndex (== snapFormatDraft) tagFormats)
          (_, picked) <- withValue presetIx (selectWith (fixedW 200) tagFormats)
          when (picked /= presetIx) $ put formatDraft (tagFormats !! picked)
        note $
          if valid
            then
              maybe "" (\p -> "Tags look like " <> renderTag snapFormatDraft p <> ".") current
                <> (if length (repoPackages r) > 1 && not ("{name}" `T.isInfixOf` snapFormatDraft) then " Include {name}: the packages would share tags." else "")
            else "Tags need {version}, and can't hold spaces or ~^:?*[\\"
        rowWith (fillW . gap 8 . itemsCenter . tight) $ do
          labelWith (tight . ink palMuted) "Push them to"
          textInputConfigured defaultTextInputConfig {ticLayout = fixedW 200 . fixedH 34} remoteDraft
      section "Building" $ do
        checkbox "Run hlint on the release" hlintDraft
        checkbox "Build the tarball after making it" buildDraft
        checkbox "Build against this repository's own dependencies" siblingsDraft
        checkbox "Dry run: log uploads and pushes instead of doing them" dryRunDraft
      section "Display" $
        rowWith (fillW . gap 8 . itemsCenter . tight) $ do
          labelWith (tight . ink palMuted) "Scale the window's contents"
          selectWith (fixedW 200) (map snd uiScales) scaleDraft
      columnWith (fillW . gap 12 . tight) $ do
        note ("cabal " <> maybe "not found" (showVersion . snd) (stCabal st) <> ". Tag settings are saved in .cabalist/config; the rest apply to every repository.")
        separator
        buttonsRow "Save" primary (isJust repo && (not valid || T.null (T.strip snapRemoteDraft)))
  forM_ chosen $ \((), c) -> do
    case c of
      ChoiceOk -> liftIO $ do
        forM_ repo $ \r -> saveSettings env (repoConfig r) {cfgTagFormat = T.strip snapFormatDraft, cfgRemote = T.strip snapRemoteDraft}
        saveUserSettings
          env
          UserSettings
            { usOptions = (stOptions st) {optHlint = snapHlintDraft, optBuild = snapBuildDraft, optSiblings = snapSiblingsDraft}
            , usDryRun = snapDryRunDraft
            , usUiScale = maybe 1 fst (listToMaybe (drop snapScaleDraft uiScales))
            }
      _ -> pure ()
    put settingsOpen False
  where
    valid = validTagFormat (T.strip snapFormatDraft)
    section title body = columnWith (fillW . gap 10 . tight) $ do
      labelWith (tight . fontSemiBold . ink palText) title
      body

--------------------------------------------------------------------------------
-- Keyboard

-- | Ctrl+R refreshes; up and down move through the packages while no modal
-- is open and no text field has the keys. Escape is handled directly by open
-- dialogs and the More popup.
keyboardShortcuts :: Frame -> NanoUI ()
keyboardShortcuts frame@Frame {vars = Vars {..}, ..} = do
  whenM (shortcut (K.ctrl <> K.key 'r')) $ liftIO (refresh frame)
  let names = map pkgName packages
      ix = maybe 0 (\p -> fromMaybe 0 (findIndex (== pkgName p) names)) current
      move d = do
        let nextIx = ix + d
        forM_ (listToMaybe (drop nextIx names)) $ \name -> do
          put selected (Just name)
          mList <- liftIO (readIORef (vcListWid cache))
          forM_ mList $ \w ->
            scrollRectIntoView w (Rect 0 (fromIntegral nextIx * 52) 1 52) ScrollNearest ScrollInstant
  whenM (keyPressed KeyDown) (move 1)
  whenM (keyPressed KeyUp) (when (ix > 0) (move (-1)))

--------------------------------------------------------------------------------
-- Small helpers

small :: (Palette -> Color) -> Text -> NanoUI ()
small colour = labelWith (tight . fontSize sizeSmall . ink colour)

countOf :: Int -> Text -> Text
countOf k noun = tshow k <> " " <> noun <> (if k == 1 then "" else "s")

-- | Open a web page in the default browser.
--
-- On Windows, process quotes every argument, and rundll32 cannot read a
-- quoted @url.dll,FileProtocolHandler@, so the page is handed to Explorer.
openUrl :: Text -> IO ()
openUrl url = void (try (void (spawnProcess opener (args <> [T.unpack url]))) :: IO (Either SomeException ()))
  where
    (opener, args) = case os of
      "mingw32" -> ("explorer", [])
      "darwin" -> ("open", [])
      _ -> ("xdg-open", [])
