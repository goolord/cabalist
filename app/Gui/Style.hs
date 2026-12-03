{-# LANGUAGE MultiWayIf #-}

-- | The app's adaptive palette and nano-ui theme, plus the visual primitives
-- the view is built from: tiered buttons, monochrome stroke icons, left-accent
-- callouts, resizable pane splitters, and the interactive release track.
--
-- Disciplined warm-neutral surfaces with Hackage violet reserved for the
-- primary release action and subtle selection marks. Semantic tones stay
-- quiet and unmistakable: sage for done/released, amber for attention, coral
-- for failure.
module Gui.Style
  ( Palette (..)
  , darkPalette
  , lightPalette
  , palette
  , paletteFor
  , themeFor
  , appTheme
  , ink
    -- * Type scale
  , sizeMicro
  , sizeSmall
  , sizeBody
  , sizeTitle
  , sizeDisplay
    -- * Buttons
  , secondary
  , quiet
  , amberPill
  , actionButton
  , actionButton'
  , iconActionButton
  , compactButton
  , compactButton'
  , iconCompactButton
  , iconCompactButton'
  , dropdownButton'
    -- * Surfaces and callouts
  , surface
  , noticeBox
  , vSplitter
  , hSplitter
    -- * Icons
  , icon
  , iconCheck
  , iconCross
  , iconDot
  , iconChevronDown
  , iconFolder
  , iconRefresh
  , iconKey
  , iconSettings
  , iconTerminal
  , iconBranch
  , iconExternal
  , iconCopy
  , iconRetry
  , iconWarning
  , iconPackage
    -- * Release track
  , Stop (..)
  , releaseTrack
  , drawKey
  )
where

import Control.Monad (unless, when)
import Data.Char (ord)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Traversable (for)
import Data.Word (Word8)
import Gui.State (ThemeMode (..))
import NanoUI
import NanoUI.Adornment qualified as A
import NanoUI.Backend (colorToWord32, mix64)
import NanoUI.Widgets.Custom (CustomWidgetSpec (..), customWidget, defaultCustomWidgetSpec, runCanvasFor)

data Palette = Palette
  { palIsDark :: !Bool
  , palGround :: !Color
  -- ^ The main workspace canvas.
  , palWell :: !Color
  -- ^ Recessed lists, inputs, and the log console.
  , palChrome :: !Color
  -- ^ Header toolbar and activity bar framing.
  , palRaised :: !Color
  -- ^ Dialogs, popups, and hover lifts.
  , palControl :: !Color
  -- ^ Secondary button fill.
  , palHover :: !Color
  , palPressed :: !Color
  , palLine :: !Color
  -- ^ Crisp hairlines and unreached track segments.
  , palBorder :: !Color
  -- ^ Input borders, secondary buttons, popups.
  , palSelect :: !Color
  -- ^ Selected row fill.
  , palText :: !Color
  , palMuted :: !Color
  , palQuiet :: !Color
  , palPurple :: !Color
  -- ^ Hackage violet: the fill of the primary release action.
  , palPurpleInk :: !Color
  -- ^ Crisp tint of it for small marks: current stop, active row bar.
  , palSage :: !Color
  , palAmber :: !Color
  , palCoral :: !Color
  }

rgb :: Word8 -> Word8 -> Word8 -> Color
rgb r g b = colorRGBA r g b 255

-- | Balanced neutral graphite — neither cool slate nor heavy brown — tuned
-- for >= 5.5:1 contrast and calm surface separation.
darkPalette :: Palette
darkPalette =
  Palette
    { palIsDark = True
    , palGround = rgb 29 29 29
    , palWell = rgb 23 23 23
    , palChrome = rgb 34 34 34
    , palRaised = rgb 40 40 41
    , palControl = rgb 50 49 50
    , palHover = rgb 62 61 62
    , palPressed = rgb 42 42 43
    , palLine = rgb 52 51 52
    , palBorder = rgb 74 73 75
    , palSelect = rgb 46 44 50
    , palText = rgb 238 237 234
    , palMuted = rgb 186 185 184
    , palQuiet = rgb 155 154 154
    , palPurple = rgb 116 95 176
    , palPurpleInk = rgb 176 159 225
    , palSage = rgb 138 194 147
    , palAmber = rgb 227 182 105
    , palCoral = rgb 232 128 118
    }

-- | Calm neutral-warm matte paper light mode, no glare.
lightPalette :: Palette
lightPalette =
  Palette
    { palIsDark = False
    , palGround = rgb 249 248 246
    , palWell = rgb 241 240 236
    , palChrome = rgb 245 244 240
    , palRaised = rgb 255 254 253
    , palControl = rgb 236 235 230
    , palHover = rgb 226 224 218
    , palPressed = rgb 216 214 208
    , palLine = rgb 221 219 214
    , palBorder = rgb 193 190 185
    , palSelect = rgb 234 230 241
    , palText = rgb 30 30 31
    , palMuted = rgb 87 85 86
    , palQuiet = rgb 118 116 117
    , palPurple = rgb 101 78 165
    , palPurpleInk = rgb 97 74 162
    , palSage = rgb 44 130 73
    , palAmber = rgb 166 101 14
    , palCoral = rgb 187 53 47
    }

palette :: Palette
palette = darkPalette

paletteFor :: ThemeMode -> Maybe Appearance -> Palette
paletteFor ThemeDark _ = darkPalette
paletteFor ThemeLight _ = lightPalette
paletteFor ThemeSystem (Just AppearanceLight) = lightPalette
paletteFor ThemeSystem _ = darkPalette

-- | Sizes of the type scale: micro metadata, small notes, body, titles, display.
sizeMicro, sizeSmall, sizeBody, sizeTitle, sizeDisplay :: Float
sizeMicro = 12.5
sizeSmall = 13.5
sizeBody = 16
sizeTitle = 19.5
sizeDisplay = 28

appTheme :: Theme
appTheme = themeFor darkPalette

themeFor :: Palette -> Theme
themeFor p =
  defaultTheme
    { themeWindow = palGround p
    , themePage = Nothing
    , themePanel = mkStyle (palRaised p) (palLine p) (palHover p) (palPressed p) 8
    , themeFloatingWindow = mkStyle (palRaised p) (palBorder p) (palRaised p) (palRaised p) 10
    , themePopup = mkStyle (palRaised p) (palBorder p) (palRaised p) (palRaised p) 8
    , themeButton = mkStyle (palControl p) (palBorder p) (palHover p) (palPressed p) 6
    , themeInput = mkStyle (palWell p) (palBorder p) (palWell p) (palWell p) 6
    , themeSeparator = palLine p
    , themeAccent = palPurple p
    , themeMuted = palMuted p
    , themeRed = palCoral p
    , themeOrange = palAmber p
    , themeYellow = palAmber p
    , themeGreen = palSage p
    , themePurple = palPurple p
    , themeSuccess = palSage p
    , themeWarning = palAmber p
    , themeDanger = palCoral p
    , themeOverlayDim = if palIsDark p then colorRGBA 0 0 0 155 else colorRGBA 18 18 22 95
    , themeOnAccent = colorRGBA 255 255 255 255
    , themeSelection = let c = palPurpleInk p in colorRGBA (colorR c) (colorG c) (colorB c) (if palIsDark p then 72 else 54)
    , themeFocusRing = palPurpleInk p
    , themeLink = palText p
    , themeShadow = if palIsDark p then colorRGBA 0 0 0 120 else colorRGBA 0 0 0 42
    , themeDisabledFade = 0.55
    }
  where
    mkStyle bg border hover active radius =
      Style
        { styleBg = bg
        , styleFg = palText p
        , styleBorder = border
        , styleBorderWidth = 1
        , styleCornerRadius = radius
        , styleHoverBg = hover
        , styleActiveBg = active
        , styleBorderSides = 15
        }

ink :: Palette -> (Palette -> Color) -> Layout -> Layout
ink pal colour = fontColor (colour pal)

-- | Secondary action button: subtle control fill with a crisp 1px border.
secondary :: Palette -> Theme -> Theme
secondary pal =
  buttonStyle $ \s ->
    s
      { styleBg = palControl pal
      , styleFg = palText pal
      , styleBorder = palBorder pal
      , styleBorderWidth = 1
      , styleHoverBg = palHover pal
      , styleActiveBg = palPressed pal
      }

-- | Borderless toolbar/overflow button that reveals its fill on hover.
quiet :: Palette -> Theme -> Theme
quiet pal = subtle . buttonStyle (foreground (palMuted pal))

-- | Crisp amber-tinted indicator pill button (used for Dry run in the header).
amberPill :: Palette -> Theme -> Theme
amberPill pal =
  buttonStyle $ \s ->
    let bg = lerpColor (palAmber pal) (palChrome pal) (if palIsDark pal then 0.86 else 0.88)
        hov = lerpColor (palAmber pal) (palChrome pal) (if palIsDark pal then 0.78 else 0.80)
        act = lerpColor (palAmber pal) (palChrome pal) (if palIsDark pal then 0.72 else 0.74)
        bd = lerpColor (palAmber pal) (palLine pal) 0.45
     in s
          { styleBg = bg
          , styleFg = palAmber pal
          , styleBorder = bd
          , styleBorderWidth = 1
          , styleCornerRadius = 5
          , styleHoverBg = hov
          , styleActiveBg = act
          }

actionButton :: Text -> NanoUI Bool
actionButton = sizedButton 34 36

actionButton' :: Text -> NanoUI Response
actionButton' = sizedButton' 34 36

iconActionButton :: Svg -> Text -> NanoUI Bool
iconActionButton ic txt = respClicked <$> adornedButton' 34 36 15 (A.leading (A.iconSized 15 ic)) txt

compactButton :: Text -> NanoUI Bool
compactButton = sizedButton 23 30

compactButton' :: Text -> NanoUI Response
compactButton' = sizedButton' 23 30

iconCompactButton :: Svg -> Text -> NanoUI Bool
iconCompactButton ic txt = respClicked <$> iconCompactButton' ic txt

iconCompactButton' :: Svg -> Text -> NanoUI Response
iconCompactButton' ic = adornedButton' 23 30 14 (A.leading (A.iconSized 14 ic))

dropdownButton' :: Text -> NanoUI Response
dropdownButton' = adornedButton' 27 36 13 (A.trailing (A.iconSized 13 iconChevronDown))

sizedButton :: Float -> Float -> Text -> NanoUI Bool
sizedButton sidePad h txt = respClicked <$> sizedButton' sidePad h txt

sizedButton' :: Float -> Float -> Text -> NanoUI Response
sizedButton' sidePad h txt = do
  fm <- uiFontMetrics
  buttonWith' (fixedWH (fromIntegral (ceiling (lineWidth fm txt + sidePad) :: Int)) h . alignMiddle) txt

adornedButton' :: Float -> Float -> Float -> A.Adornments -> Text -> NanoUI Response
adornedButton' sidePad h iconW adorns txt = do
  fm <- uiFontMetrics
  let w = fromIntegral (ceiling (lineWidth fm txt + sidePad + iconW + 7) :: Int)
  buttonConfigured' defaultButtonConfig {bcLayout = fixedWH w h . alignMiddle . gap 6, bcAdornments = adorns} txt

-- | A panel in its own colours.
surface :: Color -> Color -> Float -> (Layout -> Layout) -> NanoUI a -> NanoUI a
surface bg border radius f =
  styled (panelStyle (background bg . borderColor border . cornerRadius radius)) . panelWith f

-- | Calm left-accented notice box: subtle wash with a 3px semantic left rule
-- instead of a loud four-sided wireframe.
noticeBox :: Palette -> Color -> (Layout -> Layout) -> NanoUI a -> NanoUI a
noticeBox pal accent f =
  let bg = lerpColor accent (palGround pal) (if palIsDark pal then 0.90 else 0.92)
   in styled (panelStyle (background bg . borderLeft 3 accent . cornerRadius 6)) . panelWith f

-- | A 5px vertical resize handle centered over a 1px hairline separator.
vSplitter :: Palette -> Var Float -> Float -> Float -> NanoUI ()
vSplitter pal widthVar minV maxV = do
  cur <- readVar widthVar
  (resp, ()) <-
    customWidget
      defaultCustomWidgetSpec
        { widgetLayout = fixedW 5 . fillH
        , widgetContent = drawKey "vsplit" [palLine pal, palPurpleInk pal, palWell pal, palGround pal] []
        , widgetDraw = \dc r -> runCanvasFor dc $ do
            let active = cdcHovered dc || cdcPressed dc
                cx = rectX r + rectW r / 2
            drawRect (Rect (rectX r) (rectY r) (rectW r / 2) (rectH r)) (palWell pal)
            drawRect (Rect cx (rectY r) (rectW r / 2) (rectH r)) (palGround pal)
            if active
              then drawRect (Rect (cx - 1) (rectY r) 2 (rectH r)) (palPurpleInk pal)
              else drawRect (Rect (cx - 0.5) (rectY r) 1 (rectH r)) (palLine pal)
        , widgetCursor = Just (\_ _ _ -> UiCursorEwResize)
        }
  drag <- useDrag2DOn resp
  when (dragActive drag && v2X (dragDelta drag) /= 0) $
    writeVar widthVar (max minV (min maxV (cur + v2X (dragDelta drag))))

-- | A 5px horizontal resize handle for the top edge of the activity drawer.
hSplitter :: Palette -> Var Float -> Float -> Float -> NanoUI ()
hSplitter pal heightVar minV maxV = do
  cur <- readVar heightVar
  (resp, ()) <-
    customWidget
      defaultCustomWidgetSpec
        { widgetLayout = fillW . fixedH 5
        , widgetContent = drawKey "hsplit" [palLine pal, palPurpleInk pal, palGround pal, palChrome pal] []
        , widgetDraw = \dc r -> runCanvasFor dc $ do
            let active = cdcHovered dc || cdcPressed dc
                cy = rectY r + rectH r / 2
            drawRect (Rect (rectX r) (rectY r) (rectW r) (rectH r / 2)) (palGround pal)
            drawRect (Rect (rectX r) cy (rectW r) (rectH r / 2)) (palChrome pal)
            if active
              then drawRect (Rect (rectX r) (cy - 1) (rectW r) 2) (palPurpleInk pal)
              else drawRect (Rect (rectX r) (cy - 0.5) (rectW r) 1) (palLine pal)
        , widgetCursor = Just (\_ _ _ -> UiCursorNsResize)
        }
  drag <- useDrag2DOn resp
  when (dragActive drag && v2Y (dragDelta drag) /= 0) $
    writeVar heightVar (max minV (min maxV (cur - v2Y (dragDelta drag))))

-- | A one-colour icon, @size@ px square, centred in its row.
icon :: Float -> Color -> Svg -> NanoUI ()
icon size color = svgIconWith (fixedWH size size . alignMiddle . fontColor color)

svg :: Text -> Svg
svg body =
  either (error . ("Gui.Style: bad icon: " <>)) id . parseSvg . TE.encodeUtf8 $
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"currentColor\" stroke-width=\"1.85\" stroke-linecap=\"round\" stroke-linejoin=\"round\">"
      <> body
      <> "</svg>"

iconCheck, iconCross, iconDot, iconChevronDown :: Svg
iconFolder, iconRefresh, iconKey, iconSettings, iconTerminal :: Svg
iconBranch, iconExternal, iconCopy, iconRetry, iconWarning, iconPackage :: Svg
iconCheck = svg "<path d=\"M5 12.5l4.5 4.5L19 7.5\" stroke-width=\"2.4\"/>"
iconCross = svg "<path d=\"M7 7l10 10M17 7L7 17\" stroke-width=\"2.2\"/>"
iconDot = svg "<circle cx=\"12\" cy=\"12\" r=\"4.5\" fill=\"currentColor\" stroke=\"none\"/>"
iconChevronDown = svg "<path d=\"M6 9l6 6 6-6\"/>"
iconFolder = svg "<path d=\"M3 7a2 2 0 0 1 2-2h4l2 2h8a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V7z\"/>"
iconRefresh = svg "<path d=\"M20 12a8 8 0 1 1-2.34-5.66\"/><path d=\"M20 4v5h-5\"/>"
iconKey = svg "<circle cx=\"8.5\" cy=\"14.5\" r=\"4\"/><path d=\"M11.5 11.5L20 3\"/><path d=\"M17 6l2.5 2.5\"/><path d=\"M14.5 8.5L17 11\"/>"
iconSettings = svg "<path d=\"M4 6h5M13 6h7M4 12h11M19 12h1M4 18h3M11 18h9\"/><circle cx=\"11\" cy=\"6\" r=\"2\"/><circle cx=\"17\" cy=\"12\" r=\"2\"/><circle cx=\"9\" cy=\"18\" r=\"2\"/>"
iconTerminal = svg "<path d=\"M5 8l4 4-4 4\"/><path d=\"M12 16h7\"/>"
iconBranch = svg "<circle cx=\"6\" cy=\"6\" r=\"2.5\"/><circle cx=\"18\" cy=\"8\" r=\"2.5\"/><circle cx=\"6\" cy=\"18\" r=\"2.5\"/><path d=\"M6 8.5v7M18 10.5c0 4-12 2.5-12 5\"/>"
iconExternal = svg "<path d=\"M14 5h5v5\"/><path d=\"M10 14L19 5\"/><path d=\"M18 13v5a1 1 0 0 1-1 1H6a1 1 0 0 1-1-1V7a1 1 0 0 1 1-1h5\"/>"
iconCopy = svg "<rect x=\"9\" y=\"9\" width=\"11\" height=\"11\" rx=\"2\"/><path d=\"M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1\"/>"
iconRetry = svg "<path d=\"M4 12a8 8 0 1 0 2.34-5.66\"/><path d=\"M4 4v5h5\"/>"
iconWarning = svg "<path d=\"M12 3.5L2.8 19.5h18.4L12 3.5z\"/><path d=\"M12 10v4.5\"/><circle cx=\"12\" cy=\"17.2\" r=\"0.8\" fill=\"currentColor\" stroke=\"none\"/>"
iconPackage = svg "<path d=\"M12 3l8 4.5v9L12 21l-8-4.5v-9L12 3z\"/><path d=\"M12 12l8-4.5M12 12v9M12 12L4 7.5\"/>"

-- | A stop on the release track: its title, concrete state subtitle, and
-- what clicking it would do (when interactive from the current stage).
data Stop = Stop
  { stopName :: !Text
  , stopSub :: !Text
  , stopDoes :: !(Maybe Text)
  }

-- | The four stops of a release. Completed stops carry a crisp checkmark inside
-- a sage disc (colorblind-safe), the active stop carries a subtle outer halo
-- and inner core, and future stops are open rings. Every stop aligns its dot,
-- title, and live state subtitle on the same left vertical axis, and hovering
-- any part of an interactive stop lights the dot and label together.
releaseTrack :: Palette -> [Stop] -> Int -> Color -> NanoUI (Maybe Int)
releaseTrack pal stops at current = do
  hits <- rowWith (fillW . maxW 790 . fixedH 82 . gap 0 . tight) $
    for (zip [0 ..] stops) $ \(i, stop) -> withKey i (cell i stop)
  pure (listToMaybe [i | (i, True) <- hits])
  where
    n = length stops
    -- Equal connector spacing across stops 0..2, with stop 3 sized to carry
    -- its label cleanly toward the 790px column edge.
    share i = growW (if i == n - 1 then 0.50 else 1)
    cell i (Stop name sub does) = do
      hovVar <- useVar False
      wasHovered <- readVar hovVar
      let interactive = isJust does
          lit = interactive && wasHovered
      (dotResp, labelResp) <-
        columnWith (share i . fillH . gap 2 . tight) $ do
          dResp <- stopDot i interactive lit
          lResp <- stopLabel i name sub interactive lit
          pure (dResp, lResp)
      let nowHovered = interactive && (respHovered dotResp || respHovered labelResp)
      when (nowHovered /= wasHovered) (writeVar hovVar nowHovered)
      let tipCfg = defaultTooltipConfig {tooltipDelay = 0}
      mapM_ (tooltipConfigured tipCfg dotResp) does
      mapM_ (tooltipConfigured tipCfg labelResp) does
      pure (i, interactive && (respClicked dotResp || respClicked labelResp))
    stopDot i interactive lit =
      fst
        <$> customWidget
          defaultCustomWidgetSpec
            { widgetLayout = fillW . fixedH 29
            , widgetDamageSlop = 5
            , widgetContent =
                drawKey
                  ""
                  [current, palGround pal, palSage pal, palLine pal, palBorder pal, palWell pal]
                  [fromIntegral at, fromIntegral i, fromIntegral n, if lit then 1 else 0, if interactive then 1 else 0]
            , widgetDraw = \dc r -> runCanvasFor dc $ do
                let cx = rectX r + dotCenter
                    cy = rectY r + rectH r / 2
                    hovered = interactive && (lit || cdcHovered dc)
                when (i < n - 1) $
                  drawRect (Rect (cx + 12.5) (cy - 1) (max 0 (rectW r - dotCenter - 12.5)) 2) (lineInto (i + 1))
                when (i > 0) $
                  drawRect (Rect (rectX r) (cy - 1) (max 0 (dotCenter - 12.5)) 2) (lineInto i)
                -- Active stop halo
                when (i == at) $
                  drawCircle (V2 cx cy) 13 (withAlpha current (if palIsDark pal then 0.18 else 0.14))
                -- Dot body by state
                if
                  | i < at -> do
                      drawCircle (V2 cx cy) 8.2 (palSage pal)
                      let tickCol = if palIsDark pal then palWell pal else colorRGBA 255 255 255 255
                      drawStrokeAA (V2 (cx - 3.3) (cy + 0.2)) (V2 (cx - 0.8) (cy + 2.9)) 1.85 tickCol
                      drawStrokeAA (V2 (cx - 0.8) (cy + 2.9)) (V2 (cx + 3.6) (cy - 2.7)) 1.85 tickCol
                  | i == at -> do
                      drawCircle (V2 cx cy) 8.2 current
                      drawCircle (V2 cx cy) 2.8 (if palIsDark pal then palGround pal else colorRGBA 255 255 255 255)
                  | otherwise -> do
                      drawCircle (V2 cx cy) 7.7 (palGround pal)
                      drawStrokeCircle (V2 cx cy) 7.7 1.5 (palBorder pal)
                -- Hover ring for interactive stops
                when hovered $
                  drawStrokeCircle (V2 cx cy) 12 (1.5) (dotColour i)
            , widgetCursor = if interactive then Just (\_ _ _ -> UiCursorPointer) else Nothing
            }
    stopLabel i name sub interactive lit = do
      let titleCol
            | i == at = palText pal
            | lit = palText pal
            | i < at = palMuted pal
            | otherwise = palQuiet pal
          subCol
            | i == at = palMuted pal
            | otherwise = palQuiet pal
          titleWeight = if i == at then fontSemiBold else fontMedium
          labelBox =
            columnWith (fillW . gap 2 . tight) $ do
              labelWith (tight . fontSize sizeBody . titleWeight . fontColor titleCol) name
              unless (T.null sub) $
                labelWith (tight . fillW . singleLine . ellipsisEnd . fontSize sizeMicro . fontTabular . fontColor subCol) sub
      if interactive
        then do
          let hoverBg = if lit then lerpColor (palRaised pal) (palGround pal) 0.35 else colorTransparent
          (_, resp) <-
            styled (panelStyle (background hoverBg . borderWidth 0 . cornerRadius 6)) $
              selectableRowWith' False (direction Column . itemsStart . padLRTB 2 8 4 4 . gap 2 . fillW) labelBox
          pure resp
        else do
          (_, resp) <-
            columnWith' (fillW . padLRTB 2 8 4 4 . gap 2 . tight) labelBox
          pure resp
    -- Dot radius is 8.2; centering at x=10.2 places its left edge at x=2,
    -- aligning flush with padLeft 2 and the surrounding content column.
    dotCenter = 10.2
    reached i = i <= at
    dotColour i
      | i < at = palSage pal
      | i == at = current
      | otherwise = palQuiet pal
    lineInto i = if reached i then palSage pal else palLine pal

-- | A 'widgetContent' key covering text, colours and numbers: a custom
-- widget whose key is unchanged is not redrawn.
drawKey :: Text -> [Color] -> [Float] -> Int
drawKey txt colors numbers =
  let seed = fromIntegral (contentKey numbers)
      withColors = foldl' (\acc c -> mix64 acc (fromIntegral (colorToWord32 c))) seed colors
      key = fromIntegral (T.foldl' (\acc ch -> mix64 acc (fromIntegral (ord ch))) withColors txt)
   in if key == 0 then 1 else key
