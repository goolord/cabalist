{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RecordWildCards #-}

-- | The main window.
--
-- A release is shown as a live track of four stops (version, tag, candidate,
-- published). Each stop reports its concrete state and is a control of its
-- own: clicking the stop in hand takes the next step, and clicking one behind
-- it remakes that stop's artifact. Below the track, clear primary/secondary
-- actions move the release forward, actionable notices surface issues with
-- direct recovery controls, and structured release facts show git state,
-- commits, dirty files, and workspace dependencies at a glance.
module Gui.View
  ( ViewCache
  , newViewCache
  , appView
  )
where

import Cabalist.Config
import Cabalist.Hackage
import Cabalist.Keyring (keyringName)
import Cabalist.Package
import Cabalist.Release (Credentials (..), Options (..))
import Cabalist.Status
import Cabalist.Version (Bump (..), bumpVersion)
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
import GHC.Clock (getMonotonicTime)
import Gui.State
import Gui.Style
import NanoUI
import NanoUI.Adornment qualified as A
import NanoUI.Backend.Sdl (FileDialogId, FileDialogResult (..), askOpenFolderDialog, defaultFileDialogOptions, pollFileDialogUi, setSdlUiScale)
import NanoUI.Shortcut qualified as K
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), customWidget, defaultCustomWidgetSpec, runCanvasFor)
import System.Directory (doesDirectoryExist)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Info (os)
import System.Process (spawnProcess)

--------------------------------------------------------------------------------
-- Caches kept between frames

data ViewCache = ViewCache
  { vcVars :: !Vars
  , vcFolderDialog :: !(IORef (Maybe FileDialogId))
  , vcListWid :: !(IORef (Maybe WidgetId))
  , vcFilterWid :: !(IORef (Maybe WidgetId))
  , vcLogWid :: !(IORef (Maybe WidgetId))
  , vcInitialPath :: !FilePath
  , vcOpened :: !(IORef Bool)
  -- ^ Whether the initial repository has been opened yet.
  , vcFailSeen :: !(IORef Int)
  -- ^ The newest failed job the log has been opened for.
  , vcAutoJob :: !(IORef (Maybe Int))
  -- ^ A failed job the log was turned to without being asked, which it
  -- leaves once newer work starts.
  , vcLastDark :: !(IORef (Maybe Bool))
  -- ^ Avoids re-calling 'setTheme' every frame unless appearance changed.
  }

newViewCache :: FilePath -> IO ViewCache
newViewCache initial = do
  vcVars <- newVars
  vcFolderDialog <- newIORef Nothing
  vcListWid <- newIORef Nothing
  vcFilterWid <- newIORef Nothing
  vcLogWid <- newIORef Nothing
  vcOpened <- newIORef False
  vcFailSeen <- newIORef 0
  vcAutoJob <- newIORef Nothing
  vcLastDark <- newIORef Nothing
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

-- | Filter mode for the package list in larger monorepos.
data PkgFilter
  = FilterAll
  | FilterActive
  | FilterReleased
  deriving (Eq, Show, Enum, Bounded)

data Vars = Vars
  { selected :: !(Var (Maybe Text))
  -- ^ The package whose release shows.
  , selecting :: !(Var Bool)
  -- ^ Whether the list shows checkboxes, for releasing several at once.
  , checked :: !(Var (Set Text))
  , filterOpen :: !(Var Bool)
  , filterText :: !(Var Text)
  , filterMode :: !(Var PkgFilter)
  , sidebarW :: !(Var Float)
  , logHeight :: !(Var Float)
  , selectedJob :: !(Var (Maybe Int))
  , logOpen :: !(Var Bool)
  , moreOpen :: !(Var Bool)
  , detailsOpen :: !(Var Bool)
  , commitsExpanded :: !(Var Bool)
  , dirtyExpanded :: !(Var Bool)
  , copiedUntil :: !(Var Double)
  , bumpFor :: !(Var (Maybe Text))
  , bumpChoice :: !(Var Int)
  , bumpCommit :: !(Var Bool)
  , pending :: !(Var (Maybe Pending))
  , loginOpen :: !(Var Bool)
  , loginMode :: !(Var Int)
  , loginUser :: !(Var Text)
  , loginPass :: !(Var Text)
  , loginToken :: !(Var Text)
  , loginReveal :: !(Var Bool)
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
  , themeDraft :: !(Var Int)
  -- ^ An index into 'themeModes'.
  , closeConfirm :: !(Var Bool)
  , logSticky :: !(Var Bool)
  , logPrevY :: !(Var Float)
  , logLastCtx :: !(Var (Int, Bool))
  -- ^ (jobId, hadMetrics): distinguishes real user scroll from first-frame mount.
  , logWidest :: !(Var (Int, Int, Text))
  -- ^ The job, how many of its lines have been looked at, and the longest of
  -- them, tabs expanded. Logs only grow, so each line is looked at once.
  }

newVars :: IO Vars
newVars = do
  selected <- newVar Nothing
  selecting <- newVar False
  checked <- newVar Set.empty
  filterOpen <- newVar False
  filterText <- newVar ""
  filterMode <- newVar FilterAll
  sidebarW <- newVar 336
  logHeight <- newVar 305
  selectedJob <- newVar Nothing
  logOpen <- newVar False
  moreOpen <- newVar False
  detailsOpen <- newVar True
  commitsExpanded <- newVar False
  dirtyExpanded <- newVar False
  copiedUntil <- newVar 0
  bumpFor <- newVar Nothing
  bumpChoice <- newVar (fromEnum BumpD)
  bumpCommit <- newVar True
  pending <- newVar Nothing
  loginOpen <- newVar False
  loginMode <- newVar 0
  loginUser <- newVar ""
  loginPass <- newVar ""
  loginToken <- newVar ""
  loginReveal <- newVar False
  loginRemember <- newVar False
  settingsOpen <- newVar False
  formatDraft <- newVar ""
  remoteDraft <- newVar ""
  hlintDraft <- newVar False
  buildDraft <- newVar False
  siblingsDraft <- newVar False
  dryRunDraft <- newVar False
  scaleDraft <- newVar 0
  themeDraft <- newVar 0
  closeConfirm <- newVar False
  logSticky <- newVar True
  logPrevY <- newVar 0
  logLastCtx <- newVar (-1, False)
  logWidest <- newVar (-1, 0, "")
  pure Vars {..}

data Snapshot = Snapshot
  { snapSelected :: !(Maybe Text)
  , snapSelecting :: !Bool
  , snapChecked :: !(Set Text)
  , snapFilterOpen :: !Bool
  , snapFilterText :: !Text
  , snapFilterMode :: !PkgFilter
  , snapSidebarW :: !Float
  , snapLogHeight :: !Float
  , snapSelectedJob :: !(Maybe Int)
  , snapLogOpen :: !Bool
  , snapCommitsExpanded :: !Bool
  , snapDirtyExpanded :: !Bool
  , snapCopiedUntil :: !Double
  , snapBumpFor :: !(Maybe Text)
  , snapBumpChoice :: !Int
  , snapBumpCommit :: !Bool
  , snapPending :: !(Maybe Pending)
  , snapLoginOpen :: !Bool
  , snapLoginMode :: !Int
  , snapLoginUser :: !Text
  , snapLoginPass :: !Text
  , snapLoginToken :: !Text
  , snapLoginReveal :: !Bool
  , snapLoginRemember :: !Bool
  , snapSettingsOpen :: !Bool
  , snapFormatDraft :: !Text
  , snapRemoteDraft :: !Text
  , snapHlintDraft :: !Bool
  , snapBuildDraft :: !Bool
  , snapSiblingsDraft :: !Bool
  , snapDryRunDraft :: !Bool
  , snapScaleDraft :: !Int
  , snapThemeDraft :: !Int
  , snapCloseConfirm :: !Bool
  , snapLogSticky :: !Bool
  , snapLogPrevY :: !Float
  , snapLogLastCtx :: !(Int, Bool)
  , snapLogWidest :: !(Int, Int, Text)
  }

readSnapshot :: Vars -> IO Snapshot
readSnapshot Vars {..} = do
  snapSelected <- readVarIO selected
  snapSelecting <- readVarIO selecting
  snapChecked <- readVarIO checked
  snapFilterOpen <- readVarIO filterOpen
  snapFilterText <- readVarIO filterText
  snapFilterMode <- readVarIO filterMode
  snapSidebarW <- readVarIO sidebarW
  snapLogHeight <- readVarIO logHeight
  snapSelectedJob <- readVarIO selectedJob
  snapLogOpen <- readVarIO logOpen
  snapCommitsExpanded <- readVarIO commitsExpanded
  snapDirtyExpanded <- readVarIO dirtyExpanded
  snapCopiedUntil <- readVarIO copiedUntil
  snapBumpFor <- readVarIO bumpFor
  snapBumpChoice <- readVarIO bumpChoice
  snapBumpCommit <- readVarIO bumpCommit
  snapPending <- readVarIO pending
  snapLoginOpen <- readVarIO loginOpen
  snapLoginMode <- readVarIO loginMode
  snapLoginUser <- readVarIO loginUser
  snapLoginPass <- readVarIO loginPass
  snapLoginToken <- readVarIO loginToken
  snapLoginReveal <- readVarIO loginReveal
  snapLoginRemember <- readVarIO loginRemember
  snapSettingsOpen <- readVarIO settingsOpen
  snapFormatDraft <- readVarIO formatDraft
  snapRemoteDraft <- readVarIO remoteDraft
  snapHlintDraft <- readVarIO hlintDraft
  snapBuildDraft <- readVarIO buildDraft
  snapSiblingsDraft <- readVarIO siblingsDraft
  snapDryRunDraft <- readVarIO dryRunDraft
  snapScaleDraft <- readVarIO scaleDraft
  snapThemeDraft <- readVarIO themeDraft
  snapCloseConfirm <- readVarIO closeConfirm
  snapLogSticky <- readVarIO logSticky
  snapLogPrevY <- readVarIO logPrevY
  snapLogLastCtx <- readVarIO logLastCtx
  snapLogWidest <- readVarIO logWidest
  pure Snapshot {..}

data Frame = Frame
  { env :: Env
  , cache :: ViewCache
  , st :: AppState
  , pal :: Palette
  , vars :: Vars
  , snap :: Snapshot
  , repo :: Maybe Repo
  , packages :: [Package]
  , visiblePackages :: [Package]
  , current :: Maybe Package
  -- ^ The selected package, or the first.
  , jobs :: [Job]
  , job :: Maybe Job
  -- ^ The job the log shows: the one picked, or the one running, or the newest.
  , now :: Double
  }

prepareFrame :: Env -> ViewCache -> AppState -> Palette -> Vars -> IO Frame
prepareFrame env cache st pal vars = do
  t <- getMonotonicTime
  snap <- readSnapshot vars
  let repo = stRepo st
      packages = maybe [] repoPackages repo
      query = T.toLower (T.strip (snapFilterText snap))
      matchesQuery p = T.null query || query `T.isInfixOf` T.toLower (pkgName p) || query `T.isInfixOf` T.toLower (pkgSynopsis p)
      matchesStage p = case snapFilterMode snap of
        FilterAll -> True
        FilterActive -> (repo >>= (`repoStage` p)) /= Just StageReleased
        FilterReleased -> (repo >>= (`repoStage` p)) == Just StageReleased
      visiblePackages = filter (\p -> matchesQuery p && matchesStage p) packages
      jobs = toList (stJobs st)
  pure
    Frame
      { current = case snapSelected snap >>= \n -> find ((== n) . pkgName) packages of
          Just p -> Just p
          Nothing -> listToMaybe visiblePackages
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
  sysApp <- systemAppearance
  let pal = paletteFor (stTheme st) sysApp
  lastDark <- liftIO (readIORef (vcLastDark cache))
  when (lastDark /= Just (palIsDark pal)) $ do
    setTheme (themeFor pal)
    liftIO (writeIORef (vcLastDark cache) (Just (palIsDark pal)))
  let vars = vcVars cache
  frame <- liftIO (prepareFrame env cache st pal vars)
  openLogOnFailure frame
  setSdlUiScale (stUiScale st)
  updateWindowTitle frame
  handleCloseRequest frame

  Size winW winH <- windowSize
  dropTarget <- useDrop (Rect 0 0 winW winH)
  when (dropReceived dropTarget) $
    forM_ (listToMaybe (dropFiles dropTarget)) $ \path -> liftIO $ do
      let p = T.unpack path
      isDir <- doesDirectoryExist p
      openRepo env (if isDir then p else takeDirectory p)

  layersWith (fillW . fillH . tight) $ do
    columnWith (fillW . fillH . gap 0 . tight) $ do
      header frame
      separator
      rowWith (fillW . fillH . gap 0 . tight) $ do
        surface (palWell pal) (palWell pal) 0 (fixedW (snapSidebarW (snap frame)) . fillH . tight) $
          columnWith (fillW . fillH . gap 0 . tight) $ do
            packageList frame
            batchBar frame
        vSplitter pal (sidebarW vars) 240 520
        columnWith (fillW . fillH . gap 0 . tight) (releasePane frame)
      activity frame
    when (dropHovered dropTarget) $
      dropOverlay pal

  bumpDialog frame
  publishDialog frame
  loginDialog frame
  settingsDialog frame
  closeDialog frame
  pollFolder frame
  keyboardShortcuts frame

updateWindowTitle :: Frame -> NanoUI ()
updateWindowTitle Frame {..} =
  setWindowTitle $ case repo of
    Just r ->
      T.pack (takeFileName (repoRoot r))
        <> (if stDryRun st then " (Dry run)" else "")
        <> " — cabalist"
    Nothing -> "cabalist"

handleCloseRequest :: Frame -> NanoUI ()
handleCloseRequest Frame {vars = Vars {..}, ..} = do
  closing <- winCloseRequested <$> askWindow
  when closing $
    if any (not . jobFinished . jobStatus) jobs
      then put closeConfirm True
      else quit

dropOverlay :: Palette -> NanoUI ()
dropOverlay pal =
  panelWith (fillW . fillH . pointer PointerPass . padAll 24) $
    center $
      surface (palRaised pal) (palPurpleInk pal) 10 (padXY 28 20 . gap 8 . itemsCenter) $ do
        icon 24 (palPurpleInk pal) iconFolder
        labelWith (tight . fontSize sizeTitle . fontSemiBold . ink pal palText) "Drop folder to open repository"
        labelWith (tight . fontSize sizeSmall . ink pal palMuted) "Cabal packages in this folder or its subdirectories will be loaded."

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
      put logSticky True
    _ -> do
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

-- | The repository's identity, git branch, live status, and global controls.
header :: Frame -> NanoUI ()
header frame@Frame {..} =
  surface (palChrome pal) (palChrome pal) 0 (fillW . fixedH 55 . tight) $
    rowWith (fillW . fillH . padXY 17 0 . gap 10 . itemsCenter . tight) $ do
      rowWith (fillW . minW 0 . gap 10 . itemsCenter . tight) $ do
        let hasStatus = isJust (stLoading st) || isJust (stError st) || stHackageLoading st
        case repo of
          Just r -> do
            labelWith (tight . fontSize sizeTitle . fontSemiBold . ink pal palText) (T.pack (takeFileName (repoRoot r)))
            forM_ (repoBranch r) $ \br ->
              unless (T.null br) $ do
                (_, brResp) <-
                  surface (palWell pal) (palLine pal) 5 (padXY 7 3 . tight) $
                    rowWith' (tight . gap 5 . itemsCenter) $ do
                      icon 12 (palQuiet pal) iconBranch
                      labelWith (tight . fontMono . fontSize sizeMicro . ink pal palMuted) br
                tooltip brResp ("Current git branch: " <> br)
            let pathSizing = if hasStatus then maxW 240 else fillW . minW 0
            pathResp <-
              labelWith'
                (pathSizing . singleLine . ellipsisMiddle . tight . fontSize sizeSmall . ink pal palQuiet)
                (T.pack (repoRoot r))
            tooltip pathResp (T.pack (repoRoot r))
          Nothing ->
            rowWith (tight . gap 8 . itemsCenter) $ do
              icon 18 (palPurpleInk pal) iconPackage
              labelWith (tight . fontSize sizeTitle . fontSemiBold . ink pal palText) "cabalist"
        case (stLoading st, stError st) of
          (Just msg, _) -> spinnerWith id 14 >> labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink pal palQuiet) msg
          (_, Just err) -> labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink pal palCoral) err
          _ -> when (stHackageLoading st) $ spinnerWith id 14 >> small pal palQuiet "Asking Hackage"
      forM_ (stLoginError st) $ \e -> do
        errResp <- labelWith' (maxW 220 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink pal palCoral) e
        tooltip errResp e
      rowWith (tight . gap 6 . itemsCenter) $ do
        when (stDryRun st) $ do
          dryBtn <- styled (amberPill pal) (compactButton' "Dry run")
          tooltip dryBtn "Dry run is on: uploads and pushes are logged instead of executed. Click to open Settings."
          when (respClicked dryBtn) (openSettings frame)
        styled (quiet pal) $ do
          openBtn <- iconCompactButton' iconFolder "Open…"
          tooltip openBtn ("Open a repository (" <> K.shortcutLabel (K.cmdOrCtrl <> K.key 'o') <> ")")
          when (respClicked openBtn) (askFolder frame)
          disabledWhen (isNothing repo || isJust (stLoading st)) $ do
            refBtn <- iconCompactButton' iconRefresh "Refresh"
            tooltip refBtn ("Reload repository and Hackage status (" <> K.shortcutLabel (K.cmdOrCtrl <> K.key 'r') <> ")")
            when (respClicked refBtn) (liftIO (refresh frame))
        let hasLogin = stCredentials st /= FromCabalConfig || isJust (stCabalLogin st)
            loginBtnStyle = if hasLogin then quiet pal else secondary pal
        loginBtn <- styled loginBtnStyle (iconCompactButton' iconKey (loginLabel st))
        tooltip loginBtn (if hasLogin then "Change Hackage upload credentials" else "Set up Hackage credentials for uploading")
        when (respClicked loginBtn) (openLogin frame)
        styled (quiet pal) $ do
          setBtn <- iconCompactButton' iconSettings "Settings"
          tooltip setBtn ("Repository, build, and display settings (" <> K.shortcutLabel (K.cmdOrCtrl <> K.key ',') <> ")")
          when (respClicked setBtn) (openSettings frame)

openLogin :: Frame -> NanoUI ()
openLogin Frame {vars = Vars {..}, ..} = do
  case stCredentials st of
    UserPassword u pw -> put loginMode 1 >> put loginUser u >> put loginPass pw
    ApiToken tok -> put loginMode 2 >> put loginToken tok
    FromCabalConfig -> put loginMode 0
  put loginReveal False
  put loginRemember (stLoginSaved st)
  put loginOpen True

openSettings :: Frame -> NanoUI ()
openSettings Frame {vars = Vars {..}, ..} = do
  forM_ repo $ \r -> do
    put formatDraft (cfgTagFormat (repoConfig r))
    put remoteDraft (cfgRemote (repoConfig r))
  put hlintDraft (optHlint (stOptions st))
  put buildDraft (optBuild (stOptions st))
  put siblingsDraft (optSiblings (stOptions st))
  put dryRunDraft (stDryRun st)
  put scaleDraft (fromMaybe 0 (findIndex ((== stUiScale st) . fst) uiScales))
  put themeDraft (fromMaybe 0 (findIndex ((== stTheme st) . fst) themeModes))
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
    rowWith (fillW . fixedH 44 . padXY 14 0 . gap 4 . itemsCenter . tight) $
      if snapSelecting
        then styled (quiet pal) $ do
          whenM (compactButton "Select unreleased") (put checked (Set.fromList (map pkgName unreleased)))
          let allNames = Set.fromList (map pkgName visiblePackages)
              allChecked = not (null visiblePackages) && allNames `Set.isSubsetOf` snapChecked
          if allChecked
            then whenM (compactButton "Clear") (put checked Set.empty)
            else whenM (compactButton "All") (put checked (snapChecked <> allNames))
          flex
          whenM (compactButton "Done") (put selecting False >> put checked Set.empty)
        else do
          labelWith (tight . fontSize sizeSmall . fontMedium . fontTabular . ink pal palMuted) (countOf (length packages) "package")
          flex
          styled (quiet pal) $
            when (length packages > 1) $
              whenM (compactButton "Select") (put selecting True)
    separator
    let showFilter = length packages >= 4 || snapFilterOpen || not (T.null snapFilterText)
    scope $ when showFilter $ do
      columnWith (fillW . padXY 10 8 . gap 6 . tight) $ do
        fResp <-
          searchInputConfigured'
            defaultSearchInputConfig
              { sicPlaceholder = "Filter packages…"
              , sicDebounceMs = 0
              , sicLayout = fillW . fixedH 32
              }
            filterText
        liftIO (writeIORef (vcFilterWid cache) (Just (respId fResp)))
        when (length packages >= 4) $
          rowWith (fillW . gap 4 . itemsCenter . tight) $ do
            filterChip FilterAll "All"
            filterChip FilterActive "To release"
            filterChip FilterReleased "Released"
      separator
    forM_ repo $ \r ->
      unless (null (repoBroken r)) $ do
        columnWith (fillW . padXY 10 8 . gap 4 . tight) $
          noticeBox pal (palCoral pal) (fillW . padXY 10 8 . gap 4) $ do
            labelWith (tight . fontSize sizeMicro . fontSemiBold . ink pal palCoral)
              (countOf (length (repoBroken r)) "unreadable .cabal file")
            forM_ (repoBroken r) $ \(f, e) ->
              labelWith (tight . fillW . fontSize sizeMicro . fontMono . ink pal palMuted) (T.pack f <> ": " <> e)
        separator
    ((), listResp) <- scrollWith' (fillW . fillH . tight) $
      columnWith (fillW . gap 0 . tight) $
        if null visiblePackages && not (null packages)
          then
            columnWith (fillW . padXY 16 24 . gap 8 . itemsCenter . tight) $ do
              labelWith (tight . fontSize sizeSmall . ink pal palQuiet) "No matching packages"
              styled (quiet pal) $
                whenM (compactButton "Clear filter") (put filterText "" >> put filterMode FilterAll)
          else
            forM_ visiblePackages $ \p -> withKey (pkgName p) (packageRow frame p)
    liftIO (writeIORef (vcListWid cache) (Just (respId listResp)))
  where
    unreleased = [p | p <- packages, Just s <- [repo >>= \r -> repoStage r p], s `elem` [StageReadyToTag, StageTagged, StageCandidate, StageUploaded]]
    filterChip mode lbl = do
      let active = snapFilterMode == mode
          chipStyle =
            if active
              then secondary pal . buttonStyle (foreground (palText pal))
              else quiet pal
      styled chipStyle $
        whenM (buttonWith (growW 1 . fixedH 25 . fontSize sizeMicro . alignMiddle) lbl) (put filterMode mode)

packageRow :: Frame -> Package -> NanoUI ()
packageRow frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} p = do
  (clicked, rowResp) <-
    rowWith' (fillW . fixedH rowH . gap 0 . itemsCenter . tight) $ do
      when snapSelecting $ do
        spacerW 12
        let isChecked = pkgName p `Set.member` snapChecked
        ((), ticked) <- withValue isChecked (checkboxWith tight "")
        when (ticked /= isChecked) $
          put checked (if ticked then Set.insert (pkgName p) snapChecked else Set.delete (pkgName p) snapChecked)
      listRow pal isSelected (pkgName p) (showVersion (pkgVersion p)) note' badge
  when clicked $ put selected (Just (pkgName p)) >> put moreOpen False
  -- Right-click power-user menu without adding visual noise.
  ctxPick <- contextMenu rowResp $ do
    c1 <- menuItem "Check package"
    c2 <- menuItem "Bump version…"
    c3 <- menuItem "Copy package ID"
    menuSeparator
    c4 <- menuItem "View on Hackage"
    pure $
      listToMaybe
        [ act
        | (True, act) <-
            [ (c1, liftIO (enqueue env False [(p, ActCheck)]))
            , (c2, put selected (Just (pkgName p)) >> put bumpFor (Just (pkgName p)))
            , (c3, void (setClipboard (pkgId p)))
            , (c4, liftIO (openUrl (packageUrl (pkgName p))))
            ]
        ]
  forM_ (join ctxPick) id
  where
    rowH = 61
    isSelected = fmap pkgName current == Just (pkgName p)
    mStatus = repo >>= \r -> repoStatusOf r p
    mBusy = busyWith frame p
    lastFailed = case [j | j <- reverse jobs, pkgName (jobPackage j) == pkgName p] of
      j : _ | isFailStatus (jobStatus j) -> True
      _ -> False
    note' = case mBusy of
      Just j -> Just (jobName j <> if jobStatus j == JobQueued then " (waiting)" else "…", palPurpleInk pal, palMuted pal)
      Nothing -> case mStatus >>= \s -> Just (stage p s) of
        Nothing -> Nothing
        Just s -> Just (stageLabel s, stageColour pal s, if s == StageReleased then palQuiet pal else palMuted pal)
    badge =
      if lastFailed && isNothing mBusy
        then Just ("failed", palCoral pal)
        else case mStatus of
          Just s ->
            let wc = length (warnings p s) + maybe 0 (\r -> length (unreleasedDependencies r p)) repo
             in if wc > 0 && stage p s /= StageReleased then Just (tshow wc, palAmber pal) else Nothing
          Nothing -> Nothing
    isFailStatus = \case
      JobFailed _ -> True
      _ -> False

stageColour :: Palette -> Stage -> Color
stageColour pal = \case
  StageReleased -> palSage pal
  StageNeedsBump -> palAmber pal
  StageCommitBump -> palAmber pal
  _ -> palPurpleInk pal

-- | A clickable two-line sidebar or job row with crisp typographic hierarchy:
-- medium-weight title, right-aligned tabular version, and a smaller secondary
-- status line beneath it.
listRow :: Palette -> Bool -> Text -> Text -> Maybe (Text, Color, Color) -> Maybe (Text, Color) -> NanoUI Bool
listRow pal isSelected title version note' badge = do
  fmTitle <- resolveFontUi sizeBody WeightMedium FontStyleNormal FontRegular
  fmSmall <- resolveFontUi sizeSmall WeightNormal FontStyleNormal FontRegular
  fmMicro <- resolveFontUi sizeMicro WeightMedium FontStyleNormal FontRegular
  let noteText = maybe "" (\(t, _, _) -> t) note'
      noteDotCol = maybe (palQuiet pal) (\(_, c, _) -> c) note'
      noteTextCol = maybe (palQuiet pal) (\(_, _, tc) -> tc) note'
      badgeText = maybe "" fst badge
      badgeCol = maybe (palQuiet pal) snd badge
  (resp, ()) <-
    customWidget
      defaultCustomWidgetSpec
        { widgetLayout = fillW . fixedH 61
        , widgetContent =
            drawKey
              (T.intercalate "\0" [title, version, noteText, badgeText])
              [noteDotCol, noteTextCol, badgeCol, palWell pal, palSelect pal, palText pal, palPurpleInk pal]
              [if isSelected then 1 else 0]
        , widgetDraw = \dc r -> runCanvasFor dc $ do
            let bg
                  | isSelected = palSelect pal
                  | cdcPressed dc = palPressed pal
                  | cdcHovered dc = palRaised pal
                  | otherwise = palWell pal
                x0 = rectX r + 15
                padR = 14
                rightX = rectX r + rectW r - padR
                y1 = rectY r + 20
                y2 = rectY r + 41.5
                availW = max 24 (rectW r - 15 - padR)
                verFont = defaultTextFont {textFontSize = sizeSmall, textFontTabular = True}
                titleFont = defaultTextFont {textFontSize = sizeBody, textFontWeight = WeightMedium}
                subFont = defaultTextFont {textFontSize = sizeSmall}
                badgeFont = defaultTextFont {textFontSize = sizeMicro, textFontWeight = WeightMedium, textFontTabular = True}
                verW = if T.null version then 0 else lineWidth fmSmall version + 10
                titleAvail = max 24 (availW - verW)
                pillW = if T.null badgeText then 0 else max 21 (lineWidth fmMicro badgeText + 12)
                badgeReserve = if T.null badgeText then 0 else pillW + 8
                noteAvail = max 24 (availW - 14 - badgeReserve)
            drawRect r bg
            when isSelected $ drawRect (Rect (rectX r) (rectY r) 3 (rectH r)) (palPurpleInk pal)
            drawTextClippedWith fmTitle titleFont EllipsisEnd (Rect x0 (y1 - 11.5) titleAvail 23) AlignStart AlignMiddle title (palText pal)
            unless (T.null version) $
              drawTextWith verFont (V2 rightX y1) AlignEnd AlignMiddle version (palQuiet pal)
            unless (T.null noteText) $ do
              drawCircle (V2 (x0 + 3.5) y2) 3.1 noteDotCol
              drawTextClippedWith fmSmall subFont EllipsisEnd (Rect (x0 + 13) (y2 - 10.5) noteAvail 21) AlignStart AlignMiddle noteText noteTextCol
            unless (T.null badgeText) $ do
              let pillRect = Rect (rightX - pillW) (y2 - 9.5) pillW 19
                  pillBg = lerpColor badgeCol bg (if palIsDark pal then 0.82 else 0.84)
                  pillBd = lerpColor badgeCol bg (if palIsDark pal then 0.56 else 0.60)
              drawRoundedRect pillRect 4 pillBg
              drawStrokeRoundedRect pillRect 4 1 pillBd
              drawTextWith badgeFont (V2 (rightX - pillW / 2) y2) AlignCenter AlignMiddle badgeText badgeCol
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
    surface (palChrome pal) (palChrome pal) 0 (fillW . tight) $
      columnWith (fillW . padXY 14 12 . gap 8 . tight) $ do
        labelWith (tight . fillW . fontSize sizeSmall . fontMedium . fontTabular . ink pal palText) (countOf (length ticked) "package" <> ", dependencies first:")
        labelWith (tight . fillW . fontSize sizeMicro . ink pal palQuiet) (T.intercalate ", " (map pkgName ordered))
        rowWith (fillW . gap 6 . itemsCenter . tight) $ styled (secondary pal) $ do
          whenM (buttonWith (growW 1 . fixedH 30 . alignMiddle) "Tag and build") (queue ActTagDist)
          whenM (buttonWith (growW 1 . fixedH 30 . alignMiddle) "Upload candidates") (queue ActUpload)
        styled primary $
          whenM (buttonWith (fillW . fixedH 32 . alignMiddle) ("Publish " <> countOf (length ordered) "package" <> "…")) $
            put pending (Just (Pending ("Publish " <> countOf (length ordered) "package") [(p, ActPublish) | p <- ordered]))

--------------------------------------------------------------------------------
-- Release pane

releasePane :: Frame -> NanoUI ()
releasePane frame@Frame {..} =
  case (repo, current) of
    (Just r, Just p) ->
      scrollWith (fillW . fillH . tight) $
        columnWith (fillW . padXY 42 30 . gap 0 . tight) $
          packageRelease frame r p (repoStatusOf r p)
    (Nothing, _) -> emptyState frame
    (Just _, Nothing) ->
      center $
        columnWith (maxW 420 . gap 10 . itemsCenter . tight) $ do
          icon 28 (palQuiet pal) iconPackage
          labelWith (tight . fontSize sizeTitle . fontSemiBold . ink pal palText) "No packages here"
          labelWith (tight . fillW . alignCenter . ink pal palMuted) "cabalist lists every .cabal file git knows about. This repository has none."

emptyState :: Frame -> NanoUI ()
emptyState frame@Frame {..} =
  center $
    columnWith (maxW 440 . gap 12 . itemsCenter . tight) $ do
      icon 32 (palPurpleInk pal) iconPackage
      spacerH 2
      labelWith (tight . fontSize sizeTitle . fontSemiBold . ink pal palText) "Open a repository"
      labelWith (tight . fillW . alignCenter . ink pal palMuted) "Every Cabal package in it is listed, including those in subdirectories."
      spacerH 4
      whenM (styled primary (iconActionButton iconFolder "Open…")) (askFolder frame)
      spacerH 2
      labelWith (tight . fontSize sizeMicro . ink pal palQuiet)
        ("Or drag and drop a folder onto this window · " <> K.shortcutLabel (K.cmdOrCtrl <> K.key 'o'))

packageRelease :: Frame -> Repo -> Package -> Maybe PkgStatus -> NanoUI ()
packageRelease frame@Frame {vars = Vars {..}, ..} r p mStatus = do
  columnWith (fillW . maxW 790 . gap 0 . tight) $ do
    rowWith (fillW . gap 12 . itemsBaseline . tight) $ do
      labelWith (tight . fontSize sizeDisplay . fontSemiBold . ink pal palText) (pkgName p)
      labelWith (tight . fontSize sizeTitle . fontTabular . ink pal palMuted) (showVersion (pkgVersion p))
    unless (T.null (pkgSynopsis p)) $ do
      spacerH 5
      labelWith (tight . fillW . ink pal palMuted) (pkgSynopsis p)
    forM_ mStatus (hackageLinks pal p)
    spacerH 24
    case mStatus of
      Nothing -> rowWith (tight . gap 8 . itemsCenter) $ spinnerWith id 16 >> small pal palQuiet "Reading the repository"
      Just s -> do
        let next = stage p s
            (at, colour) = trackPosition pal next
            steps = trackSteps frame p next
            subs = trackSubtitles p s next
        clicked <-
          releaseTrack
            pal
            [Stop name sub (fst <$> step) | (name, sub, step) <- zip3 trackNames subs steps]
            at
            colour
        forM_ (clicked >>= atStop steps) snd
        spacerH 14
        labelWith (tight . fillW . ink pal palText) (hint next s)
        spacerH 14
        actions frame p s next
        let notes = warnings p s <> unreleasedDependencies r p
            unreachable = case psHackage s of
              HackageUnreachable _ -> True
              _ -> False
            missingDeps = missingInternalDeps r p
        unless (null notes) $ do
          spacerH 18
          noticeBox pal (palAmber pal) (fillW . padXY 14 12 . gap 8) $ do
            forM_ (zip [0 :: Int ..] notes) $ \(i, w) -> withKey i $
              rowWith (fillW . gap 8 . itemsStart . tight) $ do
                columnWith (padTop 2 . tight) (icon 15 (palAmber pal) iconWarning)
                columnWith (fillW . minW 0 . tight) $
                  labelWith (tight . fillW . ink pal palAmber) w
            when (unreachable || not (null missingDeps)) $
              rowWith (fillW . gap 8 . itemsCenter . padTop 2 . tight) $ do
                when unreachable $
                  styled (secondary pal) $
                    whenM (iconCompactButton iconRetry "Retry Hackage") (liftIO (refreshHackage env [pkgName p]))
                forM_ (take 2 missingDeps) $ \depName ->
                  styled (secondary pal) $
                    whenM (compactButton ("Open " <> depName)) (put selected (Just depName) >> put moreOpen False)
                when (not (null missingDeps) && length packages > 1) $
                  styled (quiet pal) $
                    whenM (compactButton "Select together") $ do
                      put selecting True
                      put checked (Set.fromList (pkgName p : missingDeps))
        spacerH 25
        separator
        spacerH 17
        collapsingWith (fillW . maxW 790) "Details" detailsOpen (facts frame r p s)

trackPosition :: Palette -> Stage -> (Int, Color)
trackPosition pal = \case
  StageNeedsBump -> (0, palAmber pal)
  StageCommitBump -> (0, palAmber pal)
  StageReadyToTag -> (1, palPurpleInk pal)
  StageTagged -> (1, palPurpleInk pal)
  StageCandidate -> (2, palPurpleInk pal)
  StageUploaded -> (3, palPurpleInk pal)
  StageReleased -> (4, palSage pal)

trackNames :: [Text]
trackNames = ["Version", "Tag", "Candidate", "Published"]

-- | Concrete state subtitle beneath each stop name so the track reads as a
-- live state machine at a glance.
trackSubtitles :: Package -> PkgStatus -> Stage -> [Text]
trackSubtitles p s next = [verSub, tagSub, candSub, pubSub]
  where
    verSub = case next of
      StageCommitBump -> showVersion (pkgVersion p) <> " · uncommitted"
      StageNeedsBump -> showVersion (pkgVersion p) <> " · bump needed"
      _ -> showVersion (pkgVersion p)
    tagSub
      | isNothing (psTagCommit s) = "not tagged"
      | not (psTagOnBranch s) = "off branch"
      | not (isPublished p s) && not (null (psUntagged s)) = countOf (length (psUntagged s)) "newer commit"
      | psTarball s = "tarball built"
      | otherwise = "tagged"
    candSub
      | psCandidateUploaded s = "on Hackage"
      | psTarball s = "ready to upload"
      | otherwise = "optional"
    pubSub
      | isPublished p s = maybe "on Hackage" (T.takeWhile (/= 'T')) (psReleasedAt s)
      | otherwise = "final step"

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

replaceTagLabel :: Text
replaceTagLabel = "Replace the tag and tarball"

atStop :: [Maybe a] -> Int -> Maybe a
atStop steps i = join (listToMaybe (drop i steps))

busyWith :: Frame -> Package -> Maybe Job
busyWith Frame {jobs = js} p =
  find (\j -> pkgName (jobPackage j) == pkgName p && not (jobFinished (jobStatus j))) js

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

hackageLinks :: Palette -> Package -> PkgStatus -> NanoUI ()
hackageLinks pal p s =
  unless (null links) $ do
    spacerH 8
    rowWith (fillW . gap 6 . itemsCenter . tight) $ do
      icon 13 (palQuiet pal) iconExternal
      clicked <-
        richTextWith (tight . fillW . fontSize sizeSmall) $
          concat
            [ [inlineWith (ink pal palQuiet) (name <> "  "), hyperlink url (T.drop (T.length "https://") url), "      "]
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

missingInternalDeps :: Repo -> Package -> [Text]
missingInternalDeps r p =
  [ pkgName q
  | q <- internalDeps (repoPackages r) p
  , Map.lookup (pkgName q) (repoHackage r) == Just HackageAbsent
  ]

unreleasedDependencies :: Repo -> Package -> [Text]
unreleasedDependencies r p =
  [ "Depends on " <> T.intercalate " and " deps <> ", which Hackage doesn't have yet. Release " <> (if length deps == 1 then "it" else "them") <> " first, or select them all and release them together."
  | not (null deps)
  ]
  where
    deps = missingInternalDeps r p

-- | Clear three-tier action hierarchy: primary Hackage violet, bordered
-- secondary action, and bordered-chevron overflow menu.
actions :: Frame -> Package -> PkgStatus -> Stage -> NanoUI ()
actions frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} p s next =
  rowWith (fillW . gap 8 . itemsCenter . tight) $ do
    case busyWith frame p of
      Just j -> do
        spinnerWith id 16
        labelWith (tight . ink pal palText) (actionLabel (jobAction j) <> (if jobStatus j == JobQueued then ", waiting" else ""))
        when (jobStatus j == JobRunning) $
          labelWith (tight . fontSize sizeSmall . fontTabular . ink pal palQuiet) (elapsed (maybe 0 (now -) (jobStarted j)))
        spacerW 4
        unless snapLogOpen $
          styled (secondary pal) $
            whenM (compactButton "Show log") (put logOpen True >> put selectedJob (Just (jobId j)))
        styled (quiet pal) $
          whenM (compactButton (if jobStatus j == JobRunning then "Stop" else "Skip")) (liftIO (cancelJob env (jobId j)))
      Nothing -> do
        forM_ (atStop steps (fst (trackPosition pal next))) $ \(txt, go) -> whenM (styled primary (actionButton txt)) go
        styled (secondary pal) $ forM_ beside $ \(txt, go) -> whenM (actionButton txt) go
    moreMenu frame p s next
  where
    steps = trackSteps frame p next
    beside = case next of
      StageCandidate -> atStop steps 3
      StageUploaded -> atStop steps 2
      _ -> Nothing

-- | Everything a release can need that is not its next step, grouped cleanly.
moreMenu :: Frame -> Package -> PkgStatus -> Stage -> NanoUI ()
moreMenu Frame {vars = Vars {..}, ..} p s next = do
  btn <- styled (quiet pal) (dropdownButton' "More")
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

-- | Structured release facts: key/value metadata, clickable workspace
-- dependencies, and actual commit / uncommitted-file lists when present.
facts :: Frame -> Repo -> Package -> PkgStatus -> NanoUI ()
facts Frame {vars = Vars {..}, snap = Snapshot {..}, ..} r p s =
  columnWith (fillW . gap 2 . padTop 6 . tight) $ do
    monoField "Directory" (displayDir (pkgDir p))
    fieldRow "Tag" $ do
      labelWith (tight . fontMono . fontSize sizeSmall . ink pal palText) (psTag s)
      let (tagNote, tagCol) = case psTagCommit s of
            Nothing -> ("not made yet", palQuiet pal)
            Just c
              | not (psTagOnBranch s) -> ("off current branch (" <> T.take 8 c <> ")", palAmber pal)
              | psTagOnHead s -> ("at HEAD (" <> T.take 8 c <> ")", palSage pal)
              | otherwise -> ("at " <> T.take 8 c, palMuted pal)
      labelWith (tight . fontSize sizeSmall . fontColor tagCol) ("· " <> tagNote)
    fieldRow "Tarball" $
      if psTarball s
        then do
          icon 13 (palSage pal) iconCheck
          labelWith (fillW . singleLine . ellipsisMiddle . tight . fontMono . fontSize sizeSmall . ink pal palMuted)
            (T.replace "\\" "/" (T.pack (".cabalist" </> T.unpack (pkgId p) <> ".tar.gz")))
        else labelWith (tight . fontSize sizeSmall . ink pal palQuiet) "Not built"
    fieldRow "Hackage" $ case psHackage s of
      HackageUnknown -> labelWith (tight . fontSize sizeSmall . ink pal palQuiet) "Asking…"
      HackageUnreachable e ->
        labelWith (fillW . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink pal palCoral) ("Unreachable: " <> e)
      HackageAbsent -> labelWith (tight . fontSize sizeSmall . ink pal palMuted) "Not on Hackage yet"
      info@(HackageVersions normal _) ->
        labelWith (fillW . singleLine . ellipsisEnd . tight . fontSize sizeSmall . fontTabular . ink pal palMuted) $
          maybe "No versions" (("Latest is " <>) . showVersion) (latestVersion info) <> " · " <> countOf (length normal) "release"
    fieldRow "Changelog" $ case psChangelog s of
      Nothing -> labelWith (tight . fontSize sizeSmall . ink pal palQuiet) "None"
      Just f -> do
        labelWith (tight . fontMono . fontSize sizeSmall . ink pal palMuted) (T.pack f)
        if psChangelogHasEntry s
          then do
            icon 13 (palSage pal) iconCheck
            labelWith (tight . fontSize sizeSmall . ink pal palSage) ("has " <> showVersion (pkgVersion p))
          else
            labelWith (tight . fontSize sizeSmall . ink pal palAmber) ("· no entry for " <> showVersion (pkgVersion p))
    forM_ (psPrevRelease s) $ \(v, t) ->
      textField "Previous release" (showVersion v <> " (" <> t <> ") · " <> countOf (psChangesSincePrev s) "commit" <> " ago")
    unless (null (pkgPublicSubLibs p)) $
      monoField "Sublibraries" (T.intercalate ", " (pkgPublicSubLibs p))
    let deps = map pkgName (internalDeps (repoPackages r) p)
        revDeps = [pkgName q | q <- repoPackages r, pkgName p `elem` pkgDeps q]
    unless (null deps) $
      fieldRow "Depends on" (packageChips deps)
    unless (null revDeps) $
      fieldRow "Used by" (packageChips revDeps)
    unless (null (psUntagged s)) $ do
      spacerH 10
      commitList (psUntagged s)
    unless (null (psDirty s)) $ do
      spacerH 10
      dirtyList (psDirty s)
  where
    fieldRow title body = rowWith (fillW . minH 29 . gap 8 . itemsCenter . tight) $ do
      labelWith (tight . fixedW 152 . fontSize sizeSmall . ink pal palQuiet) title
      rowWith (fillW . minW 0 . gap 6 . itemsCenter . tight) body
    textField title val = fieldRow title $
      labelWith (fillW . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink pal palMuted) val
    monoField title val = fieldRow title $
      labelWith (fillW . singleLine . ellipsisMiddle . tight . fontMono . fontSize sizeSmall . ink pal palMuted) val
    packageChips names =
      rowWith (fillW . wrap . gap 6 . lineGap 4 . itemsCenter . tight) $
        forM_ names $ \n -> withKey n $ do
          chipResp <- styled (secondary pal) (buttonWith' (padXY 8 2 . fixedH 25 . fontSize sizeMicro . alignMiddle) n)
          tooltip chipResp ("Open " <> n)
          when (respClicked chipResp) (put selected (Just n) >> put moreOpen False)
    commitList cs = do
      let limit = 6
          shown = if snapCommitsExpanded then cs else take limit cs
          extra = length cs - length shown
      surface (palWell pal) (palLine pal) 6 (fillW . padXY 12 10 . gap 6 . tight) $ do
        rowWith (fillW . itemsCenter . tight) $ do
          labelWith (tight . fontSize sizeMicro . fontSemiBold . ink pal palMuted)
            (countOf (length cs) "commit" <> " since tag")
          flex
          when (length cs > limit) $
            styled (quiet pal) $
              whenM (buttonWith (padXY 6 2 . fixedH 22 . fontSize sizeMicro . alignMiddle) (if snapCommitsExpanded then "Show fewer" else "Show all " <> tshow (length cs))) $
                put commitsExpanded (not snapCommitsExpanded)
        columnWith (fillW . gap 3 . tight) $
          forM_ (zip [0 :: Int ..] shown) $ \(i, line) -> withKey i $ do
            let (sha, msg) = T.breakOn " " line
            rowWith (fillW . gap 8 . itemsCenter . tight) $ do
              labelWith (tight . fontMono . fontSize sizeMicro . ink pal palPurpleInk) sha
              labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . ink pal palMuted) (T.stripStart msg)
        when (extra > 0) $
          labelWith (tight . fontSize sizeMicro . ink pal palQuiet) ("… and " <> tshow extra <> " more")
    dirtyList fs = do
      let limit = 6
          shown = if snapDirtyExpanded then fs else take limit fs
      surface (palWell pal) (palLine pal) 6 (fillW . padXY 12 10 . gap 6 . tight) $ do
        rowWith (fillW . itemsCenter . tight) $ do
          labelWith (tight . fontSize sizeMicro . fontSemiBold . ink pal palAmber)
            (countOf (length fs) "uncommitted file")
          flex
          when (length fs > limit) $
            styled (quiet pal) $
              whenM (buttonWith (padXY 6 2 . fixedH 22 . fontSize sizeMicro . alignMiddle) (if snapDirtyExpanded then "Show fewer" else "Show all " <> tshow (length fs))) $
                put dirtyExpanded (not snapDirtyExpanded)
        columnWith (fillW . gap 3 . tight) $
          forM_ (zip [0 :: Int ..] shown) $ \(i, line) -> withKey i $ do
            let (stCode, rest) = T.splitAt 2 line
                filePart = T.stripStart rest
                codeTrim = T.strip stCode
                codeCol
                  | "D" `T.isInfixOf` codeTrim = palCoral pal
                  | "A" `T.isInfixOf` codeTrim = palSage pal
                  | "M" `T.isInfixOf` codeTrim = palAmber pal
                  | otherwise = palQuiet pal
            rowWith (fillW . gap 8 . itemsCenter . tight) $ do
              labelWith (tight . fixedW 22 . fontMono . fontSize sizeMicro . fontSemiBold . fontColor codeCol) codeTrim
              labelWith (fillW . minW 0 . singleLine . ellipsisMiddle . tight . fontMono . fontSize sizeMicro . ink pal palMuted) filePart

displayDir :: FilePath -> Text
displayDir d = if d == "." then "The repository root" else T.replace "\\" "/" (T.pack d)

--------------------------------------------------------------------------------
-- Activity and the log

-- | One line on the work in hand, or on the last piece of work, and a
-- resizable log drawer beneath it when open.
activity :: Frame -> NanoUI ()
activity frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} =
  unless (null jobs) $ do
    if snapLogOpen
      then hSplitter pal logHeight 180 620
      else separator
    let activeJob = case running of
          Just j -> Just j
          Nothing -> listToMaybe (reverse jobs)
        accentCol = maybe (palQuiet pal) (statusColour pal . jobStatus) activeJob
    surface (palChrome pal) (palChrome pal) 0 (fillW . tight) $
      rowWith (fillW . fixedH 44 . gap 0 . itemsCenter . tight) $ do
        box (fixedW 3 . fillH) accentCol
        rowWith (fillW . fillH . padXY 16 0 . gap 10 . itemsCenter . tight) $ do
          rowWith (fillW . minW 0 . gap 10 . itemsCenter . tight) $ do
            case running of
              Just j -> do
                spinnerWith id 15
                labelWith (maxW 420 . singleLine . ellipsisEnd . tight . fontMedium . ink pal palText) (describe j)
                labelWith (tight . fontSize sizeSmall . fontTabular . ink pal palQuiet) (elapsed (maybe 0 (now -) (jobStarted j)))
              Nothing -> forM_ activeJob $ \j -> do
                jobMark pal (jobStatus j)
                labelWith (maxW 420 . singleLine . ellipsisEnd . tight . fontMedium . ink pal palText) (describe j)
                labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . fontTabular . fontColor (outcomeColour pal (jobStatus j))) (outcome now j)
            unless (waiting == 0) $ labelWith (tight . fontSize sizeSmall . fontTabular . ink pal palQuiet) (tshow waiting <> " more waiting")
          rowWith (tight . gap 6 . itemsCenter) $ do
            -- Only show Retry on the bar when the log drawer isn't already
            -- showing Retry for the exact same job right underneath.
            let logShowsSameJob = snapLogOpen && fmap jobId job == fmap jobId activeJob
            when (isNothing running && waiting == 0 && not logShowsSameJob) $
              forM_ activeJob $ \j ->
                when (isRetryable (jobStatus j)) $
                  styled (secondary pal) $
                    whenM (iconCompactButton iconRetry "Retry") (liftIO (retryJob env j))
            styled (quiet pal) $ do
              when (isJust running || waiting > 0) $
                whenM (compactButton "Stop all") (liftIO (cancelAll env))
              logBtn <- iconCompactButton' iconTerminal (if snapLogOpen then "Hide log" else "Show log")
              tooltip logBtn ("Toggle activity log (" <> K.shortcutLabel (K.cmdOrCtrl <> K.key 'l') <> ")")
              when (respClicked logBtn) (put logOpen (not snapLogOpen))
    when snapLogOpen $ do
      separator
      rowWith (fillW . fixedH snapLogHeight . gap 0 . tight) $ do
        jobList frame
        separator
        logView frame
  where
    running = find ((== JobRunning) . jobStatus) jobs
    waiting = length (filter ((== JobQueued) . jobStatus) jobs)

isRetryable :: JobStatus -> Bool
isRetryable = \case
  JobFailed _ -> True
  JobCancelled _ -> True
  _ -> False

statusColour :: Palette -> JobStatus -> Color
statusColour pal = \case
  JobSucceeded -> palSage pal
  JobFailed _ -> palCoral pal
  JobRunning -> palPurpleInk pal
  _ -> palQuiet pal

outcomeColour :: Palette -> JobStatus -> Color
outcomeColour pal = \case
  JobFailed _ -> palCoral pal
  _ -> palQuiet pal

describe :: Job -> Text
describe j = jobName j <> " " <> pkgId (jobPackage j)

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

jobMark :: Palette -> JobStatus -> NanoUI ()
jobMark pal = \case
  JobQueued -> icon 10 (palQuiet pal) iconDot
  JobRunning -> spinnerWith id 14
  JobSucceeded -> icon 15 (palSage pal) iconCheck
  JobFailed _ -> icon 15 (palCoral pal) iconCross
  JobCancelled _ -> icon 15 (palQuiet pal) iconCross

jobList :: Frame -> NanoUI ()
jobList Frame {vars = Vars {..}, snap = Snapshot {..}, ..} =
  surface (palWell pal) (palWell pal) 0 (fixedW snapSidebarW . fillH . tight) $
    columnWith (fillW . fillH . gap 0 . tight) $ do
      rowWith (fillW . fixedH 40 . padXY 15 0 . itemsCenter . tight) $ do
        labelWith (tight . fontSize sizeSmall . fontMedium . fontTabular . ink pal palMuted) (countOf (length jobs) "step")
        flex
        styled (quiet pal) $ disabledWhen (not (any (jobFinished . jobStatus) jobs)) $
          whenM (compactButton "Clear finished") (liftIO (clearFinished env))
      separator
      scrollWith (fillW . fillH . tight) $
        columnWith (fillW . gap 0 . tight) $
          forM_ (reverse jobs) $ \j -> withKey (jobId j) $
            rowWith (fillW . fixedH 61 . gap 0 . itemsCenter . tight) $ do
              let isSel = Just (jobId j) == fmap jobId job
                  noteCol = case jobStatus j of
                    JobFailed _ -> palCoral pal
                    _ -> palQuiet pal
              clicked <- listRow pal isSel (describeShort j) "" (Just (outcome now j, statusColour pal (jobStatus j), noteCol)) Nothing
              when clicked $ liftIO (writeIORef (vcAutoJob cache) Nothing) >> put selectedJob (Just (jobId j)) >> put logSticky True
              unless (jobFinished (jobStatus j)) $ do
                styled (quiet pal) $ whenM (compactButton (if jobStatus j == JobRunning then "Stop" else "Skip")) (liftIO (cancelJob env (jobId j)))
                spacerW 8
  where
    describeShort j = jobName j <> ", " <> pkgName (jobPackage j)

-- | The chosen job's output on a recessed terminal well. Auto-scrolls to the
-- bottom when opening or switching jobs and whenever following new output;
-- scrolling up disengages follow until the user scrolls back or clicks Follow.
logView :: Frame -> NanoUI ()
logView Frame {vars = Vars {..}, snap = Snapshot {..}, ..} =
  columnWith (fillW . fillH . gap 0 . tight) $ do
    surface (palChrome pal) (palChrome pal) 0 (fillW . fixedH 40 . tight) $
      rowWith (fillW . fillH . padXY 16 0 . gap 8 . itemsCenter . tight) $ do
        labelWith (fillW . minW 0 . singleLine . ellipsisEnd . tight . fontSize sizeSmall . fontMedium . ink pal palMuted) (maybe "" describe job)
        forM_ job $ \j -> do
          when (isRetryable (jobStatus j)) $
            styled (secondary pal) $
              whenM (iconCompactButton iconRetry "Retry") (liftIO (retryJob env j))
          styled (quiet pal) $ do
            unless snapLogSticky $ whenM (compactButton "Follow") (put logSticky True)
            let justCopied = now < snapCopiedUntil
            if justCopied
              then do
                wakeAfter (max 0.1 (snapCopiedUntil - now))
                styled (buttonStyle (foreground (palSage pal))) $
                  void (iconCompactButton iconCheck "Copied")
              else
                whenM (iconCompactButton iconCopy "Copy") $ do
                  void (setClipboard (T.unlines (toList (jobLog j))))
                  put copiedUntil (now + 1.6)
                  wakeAfter 1.6
    separator
    let logLines = maybe Seq.empty jobLog job
        n = Seq.length logLines
        jid = maybe (-1) jobId job
        (seenJob, seen, widest0) = snapLogWidest
        widest
          | seenJob == jid && seen <= n = foldl' longer widest0 (Seq.drop seen logLines)
          | otherwise = foldl' longer "" logLines
    when ((seenJob, seen, widest0) /= (jid, n, widest)) (put logWidest (jid, n, widest))
    fmMono <- resolveFontUi sizeSmall WeightNormal FontStyleNormal FontMono
    widestW <- lineWidthUi fmMono widest
    mLogWid <- liftIO (readIORef (vcLogWid cache))
    metrics <- maybe (pure Nothing) getScrollMetrics mLogWid
    let (prevJid, hadMetrics) = snapLogLastCtx
        sameContext = hadMetrics && prevJid == jid
        offset = maybe (V2 0 0) scrollOffset metrics
        viewH = maybe 200 (rectH . scrollViewport) metrics
        estMaxOff = max 0 (fromIntegral n * logRowH + 12 - viewH)
        maxOff = maybe estMaxOff (max estMaxOff . v2Y . scrollRange) metrics
        curY = v2Y offset
        userScrolled = sameContext && abs (curY - snapLogPrevY) > 1.5
        atBottom = maxOff <= 0 || curY >= maxOff - 10
        sticky
          | not sameContext = snapLogSticky
          | userScrolled = atBottom
          | otherwise = snapLogSticky
        targetY = if sticky then maxOff else min maxOff curY
    case (mLogWid, metrics) of
      (Just w, Just _) -> do
        when (abs (targetY - curY) > 0.5) $ setScrollOffset w (V2 (v2X offset) targetY)
        when (sticky /= snapLogSticky) (put logSticky sticky)
        when (abs (targetY - snapLogPrevY) > 0.5 || not sameContext) (put logPrevY targetY)
        put logLastCtx (jid, True)
      _ ->
        put logLastCtx (jid, False)
    let firstVis = max 0 (floor (targetY / logRowH) - 2)
        lastVis = min (n - 1) (ceiling ((targetY + viewH) / logRowH) + 2)
    surface (palWell pal) (palWell pal) 0 (fillW . fillH . tight) $ do
      ((), logResp) <- withKey ("log" :: Text) $ scroll2DWith' (fillW . fillH) $
        columnWith (padXY 16 6 . gap 0 . tight . minW (max 900 (widestW + 32))) $ do
          when (firstVis > 0) $ spacerH (fromIntegral firstVis * logRowH)
          forM_ [firstVis .. lastVis] $ \i -> forM_ (Seq.lookup i logLines) $ \l ->
            withKey i $ rowWith (tight . fixedH logRowH . itemsCenter) $
              labelWith (tight . fontMono . fontSize sizeSmall . fontColor (lineColour pal l)) (if T.null l then " " else expandTabs l)
          when (lastVis < n - 1) $ spacerH (fromIntegral (n - 1 - lastVis) * logRowH)
      liftIO (writeIORef (vcLogWid cache) (Just (respId logResp)))
  where
    logRowH = 21
    expandTabs = T.replace "\t" "    "
    longer w l = let l' = expandTabs l in if T.length l' > T.length w then l' else w

lineColour :: Palette -> Text -> Color
lineColour pal l
  | "$ " `T.isPrefixOf` l = palText pal
  | "# " `T.isPrefixOf` l = palPurpleInk pal
  | "✓" `T.isPrefixOf` l = palSage pal
  | "✗" `T.isPrefixOf` l || "cabalist:" `T.isPrefixOf` l = palCoral pal
  | "error" `T.isInfixOf` low = palCoral pal
  | "warning" `T.isInfixOf` low = palAmber pal
  | otherwise = palMuted pal
  where
    low = T.toLower l

--------------------------------------------------------------------------------
-- Dialogs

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

buttonsRow :: Palette -> Text -> (Theme -> Theme) -> Bool -> NanoUI (Maybe Choice)
buttonsRow pal okText okStyle okDisabled =
  rowWith (fillW . gap 8 . itemsCenter . justifyEnd . tight) $ do
    cancel <- styled (quiet pal) (actionButton "Cancel")
    ok <- disabledWhen okDisabled (styled okStyle (actionButton okText))
    pure (listToMaybe [c | (True, c) <- [(cancel, ChoiceCancel), (ok, ChoiceOk)]])

note :: Palette -> Text -> NanoUI ()
note pal = labelWith (tight . fillW . fontSize sizeSmall . ink pal palQuiet)

bumpDialog :: Frame -> NanoUI ()
bumpDialog Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  let subject = snapBumpFor >>= \n -> find ((== n) . pkgName) packages
  chosen <- dialogFor subject (\p -> "Bump " <> pkgName p) (put bumpFor Nothing) $ \p ->
    columnWith (gap 14 . minW 520 . dialogBody) $ do
      labelWith (tight . fontTabular . ink pal palMuted) ("Current version is " <> showVersion (pkgVersion p) <> ". Choose the next PVP version:")
      let bumps = [minBound .. maxBound] :: [Bump]
          pvpHint = \case
            BumpA -> "Epoch (breaking API change)"
            BumpB -> "Major (breaking change)"
            BumpC -> "Minor (backwards-compatible addition)"
            BumpD -> "Patch (fixes and documentation)"
          optionText b = showVersion (bumpVersion b (pkgVersion p)) <> " — " <> pvpHint b
      radio (map optionText bumps) bumpChoice
      let chosenBump = toEnum (max 0 (min 3 snapBumpChoice))
          nextVer = bumpVersion chosenBump (pkgVersion p)
      forM_ repo $ \r ->
        surface (palWell pal) (palLine pal) 6 (fillW . padXY 12 8 . tight) $
          rowWith (fillW . gap 8 . itemsCenter . tight) $ do
            labelWith (tight . fontSize sizeSmall . ink pal palQuiet) "Next tag:"
            labelWith (tight . fontMono . fontSize sizeSmall . ink pal palText) (renderTag (cfgTagFormat (repoConfig r)) p {pkgVersion = nextVer})
      checkbox "Commit the .cabal file and changelog" bumpCommit
      note pal "A dated entry for the new version is added to the changelog if one exists."
      separator
      buttonsRow pal "Bump version" primary False
  forM_ chosen $ \(p, c) -> do
    case c of
      ChoiceOk -> liftIO (enqueue env False [(p, ActBump (toEnum (max 0 (min 3 snapBumpChoice))) snapBumpCommit)])
      ChoiceCancel -> pure ()
    put bumpFor Nothing

publishDialog :: Frame -> NanoUI ()
publishDialog frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  chosen <- dialogFor snapPending pendingTitle (put pending Nothing) $ \pd ->
    columnWith (gap 14 . minW 540 . dialogBody) $ do
      if stDryRun st
        then
          noticeBox pal (palAmber pal) (fillW . padXY 12 10 . tight) $
            labelWith (tight . fillW . ink pal palAmber) "Dry run: the steps run, but nothing is pushed or uploaded."
        else
          noticeBox pal (palAmber pal) (fillW . padXY 12 10 . tight) $
            labelWith (tight . fillW . ink pal palAmber) "Hackage keeps every release permanently, so publishing can't be undone."
      surface (palWell pal) (palLine pal) 6 (fillW . padXY 14 10 . gap 6 . tight) $
        forM_ (zip [0 :: Int ..] (pendingSteps pd)) $ \(i, (p, a)) -> withKey i $
          rowWith (fillW . gap 8 . itemsCenter . tight) $ do
            icon 12 (palPurpleInk pal) iconDot
            labelWith (tight . fillW . fontSize sizeSmall . ink pal palText) (actionLabel a <> " " <> pkgId p <> tagOf p)
      unless (stDryRun st) $
        note pal ("Each tag is pushed to " <> remote <> " first.")
      let missingLogin = isNothing (stCabalLogin st) && stCredentials st == FromCabalConfig && not (stDryRun st)
      when missingLogin $
        noticeBox pal (palCoral pal) (fillW . padXY 12 10 . gap 8 . tight) $ do
          labelWith (tight . fillW . ink pal palCoral) "cabal has no Hackage login configured. Log in before publishing."
          styled (secondary pal) $
            whenM (iconCompactButton iconKey "Log in to Hackage…") $
              put pending Nothing >> openLogin frame
      separator
      buttonsRow pal (pendingTitle pd) primary missingLogin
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
          revealToggle =
            A.trailing $
              A.control $
                styled (quiet pal) $
                  whenM (buttonWith (padXY 6 2 . fixedH 22 . fontSize sizeMicro . alignMiddle) (if snapLoginReveal then "Hide" else "Show")) $
                    put loginReveal (not snapLoginReveal)
      radio [fromConfig, "Username and password", "API token"] loginMode
      scope $ case snapLoginMode of
        1 -> columnWith (fillW . gap 10 . tight) $ do
          textInputConfigured defaultTextInputConfig {ticPlaceholder = "Username", ticLayout = fillW . fixedH 34} loginUser
          textInputConfigured
            defaultTextInputConfig
              { ticPlaceholder = "Password"
              , ticPassword = not snapLoginReveal
              , ticLayout = fillW . fixedH 34
              , ticAdornments = revealToggle
              }
            loginPass
        2 ->
          textInputConfigured
            defaultTextInputConfig
              { ticPlaceholder = "API token"
              , ticPassword = not snapLoginReveal
              , ticLayout = fillW . fixedH 34
              , ticAdornments = revealToggle
              }
            loginToken
        _ -> pure ()
      let keyring = envKeyring env
      when (keyring && snapLoginMode /= 0) $
        checkbox ("Remember it in " <> keyringName) loginRemember
      note pal $
        if
          | keyring && snapLoginMode /= 0 && snapLoginRemember -> "Saved in " <> keyringName <> ", for the next time cabalist starts."
          | keyring && stLoginSaved st -> "The login saved in " <> keyringName <> " will be removed."
          | snapLoginMode == 0 -> "cabal reads its config for each upload."
          | otherwise -> "Kept in memory until cabalist closes."
      separator
      buttonsRow pal "Use this login" primary (not complete)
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
    columnWith (gap 16 . minW 560 . dialogBody) $ do
      forM_ repo $ \r -> do
        section "Tags" $ do
          rowWith (fillW . gap 8 . itemsCenter . tight) $ do
            textInputConfigured defaultTextInputConfig {ticLayout = fixedH 35 . fillW} formatDraft
            let presetIx = fromMaybe 0 (findIndex (== snapFormatDraft) tagFormats)
            (_, picked) <- withValue presetIx (selectWith (fixedW 210) tagFormats)
            when (picked /= presetIx) $ put formatDraft (tagFormats !! picked)
          let missingName = length (repoPackages r) > 1 && not ("{name}" `T.isInfixOf` snapFormatDraft)
          labelWith (tight . fillW . fontSize sizeSmall . ink pal (if not valid then palCoral else if missingName then palAmber else palQuiet)) $
            if valid
              then
                maybe "" (\p -> "Tags look like " <> renderTag snapFormatDraft p <> ".") current
                  <> (if missingName then " Include {name}: the packages would share tags." else "")
              else "Tags need {version}, and can't hold spaces or ~^:?*[\\"
          rowWith (fillW . gap 8 . itemsCenter . tight) $ do
            labelWith (tight . fixedW 220 . ink pal palMuted) "Push tags to remote"
            textInputConfigured defaultTextInputConfig {ticLayout = fixedW 210 . fixedH 35} remoteDraft
        separator
      section "Building" $ do
        checkbox "Run hlint on the release" hlintDraft
        checkbox "Build the tarball after making it" buildDraft
        checkbox "Build against this repository's own dependencies" siblingsDraft
        checkbox "Dry run: log uploads and pushes instead of doing them" dryRunDraft
      separator
      section "Display" $ do
        rowWith (fillW . gap 8 . itemsCenter . tight) $ do
          labelWith (tight . fixedW 220 . ink pal palMuted) "Appearance"
          selectWith (fixedW 210) (map snd themeModes) themeDraft
        rowWith (fillW . gap 8 . itemsCenter . tight) $ do
          labelWith (tight . fixedW 220 . ink pal palMuted) "Scale the window's contents"
          selectWith (fixedW 210) (map snd uiScales) scaleDraft
      columnWith (fillW . gap 12 . tight) $ do
        note pal ("cabal " <> maybe "not found" (showVersion . snd) (stCabal st) <> ". Tag settings save in .cabalist/config; the rest apply globally.")
        separator
        buttonsRow pal "Save" primary (isJust repo && (not valid || T.null (T.strip snapRemoteDraft)))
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
            , usTheme = maybe ThemeDark fst (listToMaybe (drop snapThemeDraft themeModes))
            }
      _ -> pure ()
    put settingsOpen False
  where
    valid = validTagFormat (T.strip snapFormatDraft)
    section title body = columnWith (fillW . gap 10 . tight) $ do
      labelWith (tight . fontSize sizeBody . fontSemiBold . ink pal palText) title
      body

closeDialog :: Frame -> NanoUI ()
closeDialog Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  chosen <- dialogFor (if snapCloseConfirm then Just () else Nothing) (const "Stop running release steps?") (put closeConfirm False) $ \() ->
    columnWith (gap 14 . minW 440 . dialogBody) $ do
      labelWith (tight . fillW . ink pal palMuted) "A release step is still running. Closing now will cancel active work."
      separator
      rowWith (fillW . gap 8 . itemsCenter . justifyEnd . tight) $ do
        keep <- styled (quiet pal) (actionButton "Keep running")
        stop <- styled destructive (actionButton "Stop and quit")
        pure (listToMaybe [c | (True, c) <- [(keep, ChoiceCancel), (stop, ChoiceOk)]])
  forM_ chosen $ \((), c) -> do
    put closeConfirm False
    case c of
      ChoiceOk -> liftIO (cancelAll env) >> quit
      ChoiceCancel -> pure ()

--------------------------------------------------------------------------------
-- Keyboard

-- | Standard desktop shortcuts: Ctrl+O opens a repo, Ctrl+R refreshes,
-- Ctrl+L toggles the log, Ctrl+, opens Settings, Ctrl+F filters packages,
-- Up/Down navigate packages, and Space toggles selection in batch mode.
keyboardShortcuts :: Frame -> NanoUI ()
keyboardShortcuts frame@Frame {vars = Vars {..}, snap = Snapshot {..}, ..} = do
  whenM (shortcut (K.cmdOrCtrl <> K.key 'r')) $ liftIO (refresh frame)
  whenM (shortcut (K.cmdOrCtrl <> K.key 'o')) $ askFolder frame
  whenM (shortcut (K.cmdOrCtrl <> K.key ',')) $ openSettings frame
  when (not (null jobs)) $
    whenM (shortcut (K.cmdOrCtrl <> K.key 'l')) $ put logOpen (not snapLogOpen)
  when (not (null packages)) $
    whenM (shortcut (K.cmdOrCtrl <> K.key 'f')) $ do
      put filterOpen True
      mFilter <- liftIO (readIORef (vcFilterWid cache))
      forM_ mFilter requestFocus
  let names = map pkgName visiblePackages
      ix = maybe 0 (\p -> fromMaybe 0 (findIndex (== pkgName p) names)) current
      move d = do
        let nextIx = ix + d
        forM_ (listToMaybe (drop nextIx names)) $ \name -> do
          put selected (Just name)
          mList <- liftIO (readIORef (vcListWid cache))
          forM_ mList $ \w ->
            scrollRectIntoView w (Rect 0 (fromIntegral nextIx * 61) 1 61) ScrollNearest ScrollInstant
  whenM (keyPressed KeyDown) (move 1)
  whenM (keyPressed KeyUp) (when (ix > 0) (move (-1)))
  when snapSelecting $
    forM_ current $ \p ->
      whenM (keyPressedOnce KeySpace) $ do
        let n = pkgName p
        put checked (if n `Set.member` snapChecked then Set.delete n snapChecked else Set.insert n snapChecked)

--------------------------------------------------------------------------------
-- Small helpers

small :: Palette -> (Palette -> Color) -> Text -> NanoUI ()
small pal colour = labelWith (tight . fontSize sizeSmall . ink pal colour)

countOf :: Int -> Text -> Text
countOf k noun = tshow k <> " " <> noun <> (if k == 1 then "" else "s")

-- | Open a web page in the default browser.
openUrl :: Text -> IO ()
openUrl url = void (try (void (spawnProcess opener (args <> [T.unpack url]))) :: IO (Either SomeException ()))
  where
    (opener, args) = case os of
      "mingw32" -> ("explorer", [])
      "darwin" -> ("open", [])
      _ -> ("xdg-open", [])
