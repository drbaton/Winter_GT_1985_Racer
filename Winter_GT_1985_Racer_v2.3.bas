'
'
' ============================================================
' TEN MEGA PRODUCTIONS
' ARCADE RACING - SPRITE ENGINE v1.0
' QB64PE
'
' Version goals:
'   - smooth sinusoidal horizontal road curves
'   - procedural vertical road profile (hills and dips)
'   - hill amplitude increased to 1250 world units (5x original)
'   - trapezoidal side slopes connect the road to the flat terrain plane
'   - perspective road segments rendered as trapezoids
'   - earth embankments / cut slopes connect road shoulders to flat terrain
'   - camera follows the road centre and road elevation
'   - roadside objects stored as world-space data
'   - roadside trees and marker posts rendered from indexed sprites
'   - object rendering uses perspective projection
'   - depth-sorted object/road rendering for natural occlusion
'   - visible objects are processed only in their matching depth slice
'   - longitudinal acceleration, braking and rolling resistance
'   - lateral steering inertia and damping
'   - outward curve drift derived from signed road curvature
'   - steering authority scales with speed; no steering movement at standstill
'   - steering acceleration increased to 20000 (2x v1.7)
'   - collision rectangle shown around the test car
'   - edge contact uses the collision rectangle width, not an oversized trigger
'   - screen-pixel collision box converted to world width at projected car depth
'   - dynamic left/right limits include curve displacement and hill projection
'   - car may enter the white/red strip but cannot cross its outer edge
'   - braking begins at the inner edge of the strip, with doubled braking force
'   - left/right strip-contact flags prepared for future damage handling
'   - car HP state prepared for future edge-contact damage (damage not active)
'   - wider dashed centre line (2x previous width)
'   - indexed 65-entry RLE sprites (transparent + 64 RGB colours), palette index 0 transparent
'   - PNG-to-BI asset pipeline; no runtime PNG loading
'   - player car sprite displayed at 2x size (collision geometry unchanged)
'   - five original NPM winter tree sprites reused without sway animation
'   - original NPM tree kind 3 is the dry/dead tree
'   - tree variants and 70/100/130% size randomized per roadside object
'   - roadside tree population doubled vs v1.0h (38 pairs per qualifying station)
'   - frame limiter removed for uncapped performance measurement
'   - trees scattered across a wider lateral X range and staggered in depth
'   - original NPM tree sprites; roadside markers restored to procedural cuboids
'   - object capacity raised to 12000
'   - tree lateral X scatter range doubled to 850..11250 world units
'   - roadside objects Shell-sorted by worldZ before rendering
'   - sprite clipping preserves original perspective scale at screen edges
'   - embedded half-size Scandinavian mountain panorama (Layer 1), enlarged 2x
'   - nearest-neighbour scaling creates deliberate retro pixel-art look
'   - mountain parallax follows instantaneous road heading at 1/10 previous strength
'   - straight road holds panorama still; bends shift it gently in opposite direction
'   - single mountain panorama; future biomes defined by world objects
'   - v1.4d: collision rectangle follows active sprite dimensions
'   - QB64PE negative image handles accepted (zero means invalid)
'   - perspective sprite coordinates use 32-bit CLNG, not 16-bit CINT
'   - off-screen sprite culling before coordinate conversion
'   - winter snow ground and snow embankment palette
'   - tree positions randomized independently across a wider lateral X axis
'   - minimal English status bar
'   - v1.7: exactly 20% fewer trees, similar longitudinal coverage
'
' Controls:
'   W / UP       - accelerate
'   S / DOWN     - brake
'   A / LEFT     - steer left
'   D / RIGHT    - steer right
'   ESC          - exit
'
' The camera follows the road elevation at the player's position.
' Camera pitch remains fixed. Embankment collisions are not
' part of this driving-physics experiment.
' ============================================================

OPTION _EXPLICIT
$EMBED:'./music.mp3','audio0'
$EMBED:'./01_engine_loop.wav','audio1'
$EMBED:'./02_gear_shift.wav','audio2'
$EMBED:'./03_brake_squeal.wav','audio3'
$EMBED:'./05_collision.wav','audio4'
$EMBED:'./06_explosion.wav','audio5'
$EMBED:'./07_coin_pickup.wav','audio6'
$EMBED:'./11_finish_crowd.wav','audio7'
$EMBED:'./12_reindeer_poop.wav','audio8'
DIM SHARED audioH(0 TO 8) AS LONG
DIM SHARED musicMuted AS INTEGER
DIM musicMenuLevel AS INTEGER, musicGameLevel AS INTEGER, musicShown AS INTEGER
DIM SHARED sfxLevel AS INTEGER
musicMenuLevel = 30: musicGameLevel = 10: sfxLevel = 20
DIM audioI AS LONG, audioLastMode AS INTEGER, audioMode AS INTEGER
DIM brakeHeld AS INTEGER, brakeNow AS INTEGER
DIM engineBytes AS STRING, enginePhase AS DOUBLE, engineRate AS DOUBLE
DIM engineSample AS DOUBLE, engineIndex AS LONG, engineCount AS LONG
DIM engineGain AS DOUBLE, engineOutRate AS LONG
CONST MUSIC_MENU_VOL = .3

TYPE RoadsideObject
    objectType AS INTEGER
    worldZ AS DOUBLE
    lateralOffset AS DOUBLE
    objectHeight AS DOUBLE
    objectWidth AS DOUBLE
    side AS INTEGER
    spriteID AS INTEGER
END TYPE

'$INCLUDE:'WGT_Sprite_Assets_v1.4c.bi'
'$INCLUDE:'WGT_NPC_Assets.bi'
'$INCLUDE:'WGT_Reindeer_Assets.bi'
'$INCLUDE:'WGT_Chick_Animation.bi'
'$INCLUDE:'WGT_Victory_Animation.bi'
'$INCLUDE:'WGT_Pickup_Assets.bi'
'$INCLUDE:'AR_Mountain_Background_v1.3.bi'

DECLARE FUNCTION RoadOffset# (worldDistance AS DOUBLE)
DECLARE FUNCTION RoadHeight# (worldDistance AS DOUBLE)
DECLARE FUNCTION RoadCurvature# (worldDistance AS DOUBLE)
DECLARE SUB LoadRacingSpriteAssets (images() AS LONG)
DECLARE SUB LoadMountainBackground ()
DECLARE SUB BuildCrateImages ()
DECLARE SUB SpawnTraffic (idx AS INTEGER, spawnAt AS DOUBLE, kinds() AS INTEGER, positions() AS DOUBLE, offsets() AS DOUBLE, velocities() AS DOUBLE, widths() AS DOUBLE, heights() AS DOUBLE, hits() AS INTEGER)
DECLARE SUB DrawSprite (spriteHandle AS LONG, centerX AS DOUBLE, baseY AS DOUBLE, widthPx AS DOUBLE, heightPx AS DOUBLE)

CONST SCREEN_W = 1280
CONST SCREEN_H = 720

CONST HORIZON_Y = 250
CONST SEGMENT_COUNT = 100
CONST SEGMENT_LENGTH = 100

' Projection parameters:
' screenY = horizon + verticalDistance * focalLength / z
CONST CAMERA_HEIGHT = 1000
CONST FOCAL_LENGTH = 50

' Road dimensions in world units.
CONST ROAD_HALF_WIDTH = 1800
CONST SHOULDER_EXTRA = 110

' Side-slope geometry: horizontal run per vertical world unit.
CONST SLOPE_RATIO = 1.5

' Horizontal road curve parameters.
CONST CURVE_LENGTH = 5000
CONST CURVE_AMPLITUDE = 6500
CONST CURVE_PHASE = 1000

' Vertical road profile parameters.
CONST HILL_WAVELENGTH = 20000
' Increased to 5x the original v0.4 amplitude.
CONST HILL_AMPLITUDE = 1250

' Driving physics (world units and seconds).
CONST MAX_SPEED = 900
CONST ENGINE_ACCELERATION = 150
CONST GEAR_TIME_FACTOR = 1.5
CONST BRAKE_DECELERATION = 720
CONST ROLLING_RESISTANCE = 42

' Steering authority doubled from v1.7.
CONST STEERING_ACCELERATION = 20000
CONST LATERAL_DRAG = 3.2
CONST MAX_LATERAL_SPEED = 1900

' Collision rectangle is defined in screen pixels, matching its debug outline.
' Its equivalent world-space width is recalculated at the car's projected depth.
DIM carCollisionHalfWidthPx AS DOUBLE
DIM carCollisionHeightPx AS DOUBLE
CONST CAR_COLLISION_BOX_BOTTOM_Y = SCREEN_H - 38

' The striped shoulder has two contours:
'   inner edge = asphalt boundary
'   outer edge = outer edge of the white/red strip
' The car may enter the strip, but must never cross its outer contour.
CONST STRIP_INNER_HALF_WIDTH = ROAD_HALF_WIDTH
CONST STRIP_OUTER_HALF_WIDTH = ROAD_HALF_WIDTH + SHOULDER_EXTRA

' Braking begins as soon as the collision box overlaps the striped strip.
CONST EDGE_LINE_BRAKING = 960
CONST EDGE_DAMAGE_PER_SECOND = 2
CONST WORLD_PER_KM = 16200
CONST TRAFFIC_COUNT = 18
CONST FUEL_IDLE = .1125
CONST FUEL_SPEED = .99
CONST MAX_CAR_HP = 100

' Centrifugal drift tuning.
' 1.0 is the full v^2 * curvature term; the scale makes
' the handling arcade-friendly rather than simulation-heavy.
CONST CURVE_FORCE_SCALE = .38

' Off-road shoulder speed loss. Embankment collisions are
' intentionally not implemented in this physics test.
CONST SHOULDER_BRAKING = 210

CONST PI# = 3.141592653589793#

' Procedural roadside-object population.
CONST MAX_ROAD_OBJECTS = 12000
CONST OBJECT_STATION_COUNT = 300
CONST TREE_PAIRS_BASE = 30
CONST TREE_PAIRS_EXTRA_STATIONS = 40
CONST OBJECT_STATION_SPACING = 700
CONST OBJECT_START_DISTANCE = 900

' Object type IDs (kept independent from their renderer).
CONST OBJECT_TREE = 1
CONST OBJECT_MARKER = 2

DIM SHARED scr AS LONG
DIM SHARED skyColor AS LONG
DIM SHARED grassColor AS LONG
DIM SHARED roadColorA AS LONG
DIM SHARED roadColorB AS LONG
DIM SHARED shoulderColorA AS LONG
DIM SHARED shoulderColorB AS LONG
DIM SHARED whiteColor AS LONG
DIM SHARED carColor AS LONG
DIM SHARED darkColor AS LONG
DIM SHARED collisionBoxColor AS LONG
DIM SHARED embankmentColorA AS LONG
DIM SHARED embankmentColorB AS LONG
DIM SHARED treeTrunkFront AS LONG
DIM SHARED treeTrunkSide AS LONG
DIM SHARED treeCrownFront AS LONG
DIM SHARED treeCrownSide AS LONG
DIM SHARED treeCrownTop AS LONG
DIM SHARED markerFront AS LONG
DIM SHARED markerSide AS LONG
DIM SHARED markerTop AS LONG
DIM SHARED markerStripe AS LONG

DIM SHARED roadObjects(1 TO MAX_ROAD_OBJECTS) AS RoadsideObject
DIM SHARED roadObjectCount AS LONG
DIM SHARED spriteImages(0 TO 12) AS LONG
DIM wreckImage AS LONG, wreckSlot AS LONG
DIM wreckX AS LONG, wreckY AS LONG, wreckGray AS LONG
DIM wreckPixel AS _UNSIGNED LONG
DIM SHARED deerImages(0 TO 4) AS LONG
DIM SHARED dungImage AS LONG
DIM SHARED deerAge(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM SHARED deerOrigin(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM SHARED deerDir(1 TO TRAFFIC_COUNT) AS INTEGER
DIM SHARED dungHit(1 TO TRAFFIC_COUNT) AS INTEGER
DIM deerFrame AS INTEGER, dungX AS DOUBLE, dungScreenX AS DOUBLE
DIM SHARED npcImages(0 TO 7) AS LONG
DIM SHARED npcModel(1 TO TRAFFIC_COUNT) AS INTEGER
DIM npcSlot AS INTEGER, npcFree AS INTEGER
DIM SHARED mountainImage AS LONG
DIM SHARED crateImages(4 TO 5, 0 TO 3) AS LONG
DIM cratePulseFrame AS INTEGER, crateFreeKind AS INTEGER, crateFreeFrame AS INTEGER

DIM trafficKind(1 TO TRAFFIC_COUNT) AS INTEGER
DIM trafficZ(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM trafficX(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM trafficSpeed(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM trafficWidth(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM trafficHeight(1 TO TRAFFIC_COUNT) AS DOUBLE
DIM trafficHit(1 TO TRAFFIC_COUNT) AS INTEGER
DIM t AS INTEGER, k AS INTEGER
DIM oldGap AS DOUBLE, newGap AS DOUBLE, hitX AS DOUBLE
DIM fuel AS DOUBLE, gameOver AS INTEGER, reason AS STRING
DIM gameClock AS DOUBLE, nowClock AS DOUBLE, elapsed AS DOUBLE
DIM sceneryCycle AS DOUBLE
DIM previousDistance AS DOUBLE, previousPlane AS DOUBLE
DIM spawnZ AS DOUBLE, damage AS DOUBLE, skidTime AS DOUBLE
DIM trafficColor AS LONG, tx AS DOUBLE, ty AS DOUBLE, tz AS DOUBLE
DIM explosionTime AS DOUBLE
DIM hudFace(0 TO 2) AS LONG
DIM virtualGear AS INTEGER, engineRPM AS DOUBLE, rpmTarget AS DOUBLE
DIM roadKmh AS DOUBLE, exhaustTime AS DOUBLE, exhaustX AS DOUBLE, exhaustY AS DOUBLE
DIM flameScale AS DOUBLE
virtualGear = 1
DIM chickFrames(0 TO 15) AS LONG
DIM victoryFrames(0 TO 15) AS LONG
DIM victoryPending AS INTEGER
DIM menuTitleImage AS LONG, menuSubtitleImage AS LONG
DIM menuTitleShadow AS LONG, menuSubtitleShadow AS LONG
DIM menuLight AS _UNSIGNED LONG
DIM menuHelp AS INTEGER, menuI AS LONG, menuX AS LONG, menuLabel AS STRING
DIM menuInk AS _UNSIGNED LONG, menuFill AS _UNSIGNED LONG, menuHover AS _UNSIGNED LONG
DIM startInMenu AS INTEGER
DIM chickHeld AS INTEGER, chickDown AS INTEGER
DIM chickStart AS DOUBLE, chickElapsed AS DOUBLE
DIM chickFrame AS LONG, chickBackdrop AS LONG
DIM pausedGame AS INTEGER, inMenu AS INTEGER, dialogChoice AS INTEGER
DIM mouseHeld AS INTEGER, mouseNow AS INTEGER, mx AS LONG, my AS LONG
DIM dialogTitle AS STRING, leftText AS STRING, rightText AS STRING, dialogStats AS STRING
DIM chickPoints AS LONG
DIM raceTime AS DOUBLE, raceDelta AS DOUBLE
DIM raceSpeedLog(0 TO 200) AS SINGLE
DIM telemetryNext AS LONG, telemetryIdx AS LONG
DIM telemetryOldSpeed AS DOUBLE, telemetryTarget AS DOUBLE, telemetryFrac AS DOUBLE
DIM telemetryEndKm AS DOUBLE, telemetryEndSpeed AS DOUBLE
DIM dialogTop AS LONG, dialogBottom AS LONG, dialogButtonY AS LONG
DIM graphX AS LONG, graphY AS LONG, graphTick AS LONG, graphStep AS LONG
DIM graphPrevX AS LONG, graphPrevY AS LONG, graphLabel AS STRING
DIM graphGrid AS _UNSIGNED LONG
DIM raceClockImage AS LONG, raceClockText AS STRING, raceClockCached AS STRING
DIM raceSeedDate AS STRING, raceSeedSeconds AS DOUBLE, raceSeedStamp AS DOUBLE
DIM newRecord AS INTEGER
DIM SHARED topTime(1 TO 2, 1 TO 3) AS DOUBLE
DIM SHARED topUser(1 TO 2, 1 TO 3) AS STRING
DIM SHARED topStamp(1 TO 2, 1 TO 3) AS STRING
DIM topHeader(1 TO 2) AS LONG
DIM rankGroup AS INTEGER, rankRow AS INTEGER, rankX AS LONG
DIM rankLine AS STRING
DIM pickupImages(0 TO 2) AS LONG
DIM pickupZ(1 TO 5) AS DOUBLE, pickupState(1 TO 5) AS INTEGER
DIM pickupI AS LONG, pickupReady AS LONG, pickupNearby AS LONG, pickupAnim AS LONG, pickupMarker AS LONG
DIM pickupGap AS DOUBLE, pickupDepth AS DOUBLE, pickupX AS DOUBLE, pickupY AS DOUBLE
DIM pickupInk AS _UNSIGNED LONG
DIM zoneNear AS DOUBLE, zoneFar AS DOUBLE, zoneT0 AS DOUBLE, zoneT1 AS DOUBLE
DIM zoneX0 AS DOUBLE, zoneX1 AS DOUBLE, zoneY0 AS DOUBLE, zoneY1 AS DOUBLE
DIM zoneW0 AS DOUBLE, zoneW1 AS DOUBLE, zoneColor AS LONG
DIM pickupMessage AS STRING
DIM hudTheme AS INTEGER, hudHeld AS INTEGER, hudDown AS INTEGER
DIM hudInk AS _UNSIGNED LONG
DIM hudProgress AS DOUBLE, hudText AS STRING
DIM finishKm AS INTEGER
CONST PICKUP_COUNT = 5
CONST PICKUP_RANGE = 405
CONST PICKUP_WARNING = 3240
DIM skidDuration AS DOUBLE, skidDirection AS DOUBLE, skidStrength AS DOUBLE
DIM grip AS DOUBLE, skidRatio AS DOUBLE
CONST FX_COUNT = 96
CONST SMOKE_COUNT = 192
CONST BLAST_DURATION = 1.4
DIM smokeX(1 TO SMOKE_COUNT) AS DOUBLE, smokeY(1 TO SMOKE_COUNT) AS DOUBLE
DIM smokeLife(1 TO SMOKE_COUNT) AS DOUBLE, smokeMax(1 TO SMOKE_COUNT) AS DOUBLE
DIM smokeVX(1 TO SMOKE_COUNT) AS DOUBLE, smokeVY(1 TO SMOKE_COUNT) AS DOUBLE
DIM smokeSize(1 TO SMOKE_COUNT) AS DOUBLE, smokeShade(1 TO SMOKE_COUNT) AS LONG
DIM fxI AS LONG, fxCursor AS LONG, fxRow AS LONG, fxSpan AS LONG
DIM fxRadius AS LONG, fxAlpha AS LONG, fxColor AS _UNSIGNED LONG
DIM smokeCredit AS DOUBLE, smokeDamage AS DOUBLE, fxFade AS DOUBLE
DIM blastStarted AS INTEGER, blastAngle AS DOUBLE, blastSpeed AS DOUBLE
DIM blastX(1 TO FX_COUNT) AS DOUBLE, blastY(1 TO FX_COUNT) AS DOUBLE
DIM blastVX(1 TO FX_COUNT) AS DOUBLE, blastVY(1 TO FX_COUNT) AS DOUBLE
DIM blastLife(1 TO FX_COUNT) AS DOUBLE, blastMax(1 TO FX_COUNT) AS DOUBLE
DIM blastSize(1 TO FX_COUNT) AS DOUBLE
DIM travelDistance AS DOUBLE
DIM speedValue AS DOUBLE
' Player position relative to the road centreline (world units).
DIM playerOffset AS DOUBLE
DIM lateralVelocity AS DOUBLE
DIM steeringInput AS DOUBLE
DIM curveCurvature AS DOUBLE
DIM curveLateralAcceleration AS DOUBLE
DIM lateralAcceleration AS DOUBLE
DIM steeringSpeedFactor AS DOUBLE
DIM edgeContact AS INTEGER
DIM leftEdgeContact AS INTEGER
DIM rightEdgeContact AS INTEGER
DIM carLeftEdge AS DOUBLE
DIM carRightEdge AS DOUBLE
DIM carContactY AS DOUBLE
DIM carPlaneZ AS DOUBLE
DIM carPlaneZLow AS DOUBLE
DIM carPlaneZHigh AS DOUBLE
DIM carPlaneZMid AS DOUBLE
DIM carPlaneRoadY AS DOUBLE
DIM carPlaneScale AS DOUBLE
DIM carPlaneRoadX AS DOUBLE
DIM carPlaneBaseOffset AS DOUBLE
DIM carHalfWidthWorld AS DOUBLE
DIM rightPlayerLimit AS DOUBLE
DIM leftPlayerLimit AS DOUBLE
DIM solveIter AS INTEGER
DIM carHP AS DOUBLE
DIM frameStep AS DOUBLE
DIM carVisualAngle AS DOUBLE
DIM carVisualTarget AS DOUBLE
DIM carAnimClock AS DOUBLE
DIM carAnimNow AS DOUBLE
DIM carAnimDT AS DOUBLE
DIM carAnimRate AS DOUBLE
DIM carAnimSlot AS INTEGER
DIM phase AS DOUBLE
DIM zNear AS DOUBLE, zFar AS DOUBLE
DIM yNear AS DOUBLE, yFar AS DOUBLE
DIM roadCenterNear AS DOUBLE, roadCenterFar AS DOUBLE
DIM roadHalfNear AS DOUBLE, roadHalfFar AS DOUBLE
DIM shoulderNear AS DOUBLE, shoulderFar AS DOUBLE
DIM groundYNear AS DOUBLE, groundYFar AS DOUBLE
DIM slopeRunNear AS DOUBLE, slopeRunFar AS DOUBLE
DIM slopeWidthNear AS DOUBLE, slopeWidthFar AS DOUBLE
DIM roadWorldNear AS DOUBLE, roadWorldFar AS DOUBLE
DIM cameraWorldX AS DOUBLE
DIM cameraRoadHeight AS DOUBLE
DIM roadHeightNear AS DOUBLE, roadHeightFar AS DOUBLE
DIM verticalNear AS DOUBLE, verticalFar AS DOUBLE
DIM segNo AS LONG
DIM stripeNo AS LONG
DIM i AS LONG
DIM station AS LONG
DIM treePair AS INTEGER
DIM treeKind AS INTEGER
DIM treeScale AS DOUBLE
DIM treeRoll AS DOUBLE
DIM sortGap AS LONG
DIM sortI AS LONG
DIM sortJ AS LONG
DIM tempObjectType AS INTEGER
DIM tempWorldZ AS DOUBLE
DIM tempLateralOffset AS DOUBLE
DIM tempObjectHeight AS DOUBLE
DIM tempObjectWidth AS DOUBLE
DIM tempObjectSide AS INTEGER
DIM tempSpriteID AS INTEGER
DIM objectIndex AS LONG
DIM objectZ AS DOUBLE
DIM objectWorldX AS DOUBLE
DIM objectRoadX AS DOUBLE
DIM objectRoadHeight AS DOUBLE
DIM objectBaseHeight AS DOUBLE
DIM objectScreenX AS DOUBLE
DIM objectBaseY AS DOUBLE
DIM objectSlopeRun AS DOUBLE
DIM objectScale AS DOUBLE
DIM quitGame AS INTEGER
DIM keyCode AS LONG
DIM fpsClock AS DOUBLE
DIM frameCount AS LONG
DIM fpsValue AS LONG
DIM horizonOffset AS DOUBLE
DIM horizonDrawX AS LONG
DIM horizonRoadSlope AS DOUBLE
DIM horizonRoadHeading AS DOUBLE

scr = _NEWIMAGE(SCREEN_W, SCREEN_H, 32)
SCREEN scr
_TITLE "TEN MEGA PRODUCTIONS - Winter GT 1985 Racer v2.3"
_AUTODISPLAY

skyColor = _RGB32(105, 182, 252)
grassColor = _RGB32(232, 239, 242) ' Snow-covered terrain
roadColorA = _RGB32(75, 75, 78)
roadColorB = _RGB32(70, 70, 73)
shoulderColorA = _RGB32(225, 225, 220)
shoulderColorB = _RGB32(190, 55, 45)
whiteColor = _RGB32(245, 245, 235)
carColor = _RGB32(210, 35, 35)
darkColor = _RGB32(20, 25, 30)
collisionBoxColor = _RGB32(255, 220, 65)
embankmentColorA = _RGB32(218, 228, 233) ' Snow on embankment
embankmentColorB = _RGB32(198, 213, 222) ' Shaded snow on embankment

treeTrunkFront = _RGB32(112, 73, 42)
treeTrunkSide = _RGB32(78, 51, 32)
treeCrownFront = _RGB32(43, 119, 49)
treeCrownSide = _RGB32(31, 83, 37)
treeCrownTop = _RGB32(74, 151, 66)
markerFront = _RGB32(215, 218, 210)
markerSide = _RGB32(145, 151, 148)
markerTop = _RGB32(240, 242, 232)
markerStripe = _RGB32(190, 55, 45)

' Load embedded indexed RLE sprite assets (car, five NPM trees, roadside marker).
RESTORE ArcadeSpriteAssetData
CALL LoadRacingSpriteAssets(spriteImages())
CALL BuildCrateImages
RESTORE NPCSpriteAssetData
CALL LoadRacingSpriteAssets(npcImages())
RESTORE ReindeerSpriteAssetData
CALL LoadRacingSpriteAssets(deerImages())
CALL BuildDungImage
RESTORE ChickAnimationData
CALL LoadRacingSpriteAssets(chickFrames())
RESTORE VictoryAnimationData
CALL LoadRacingSpriteAssets(victoryFrames())
RESTORE PickupSpriteData
CALL LoadRacingSpriteAssets(pickupImages())
menuInk = _RGB32(12, 35, 73): menuFill = _RGB32(215, 238, 253): menuHover = _RGB32(35, 75, 125)
menuLight = _RGB32(190, 225, 255)
menuTitleImage = _NEWIMAGE(8 * LEN("Winter GT 1985 Racer"), 16, 32)
menuTitleShadow = _NEWIMAGE(8 * LEN("Winter GT 1985 Racer"), 16, 32)
menuSubtitleImage = _NEWIMAGE(8 * LEN("TEN MEGA PRODUCTIONS | dec2026 | Poznan, PL"), 16, 32)
menuSubtitleShadow = _NEWIMAGE(8 * LEN("TEN MEGA PRODUCTIONS | dec2026 | Poznan, PL"), 16, 32)
_DEST menuTitleImage
CLS , _RGBA32(0, 0, 0, 0)
_FONT 16
_PRINTMODE _KEEPBACKGROUND
COLOR menuInk
_PRINTSTRING (0, 0), "Winter GT 1985 Racer"
_DEST menuTitleShadow
CLS , _RGBA32(0, 0, 0, 0)
_FONT 16
_PRINTMODE _KEEPBACKGROUND
COLOR menuLight
_PRINTSTRING (0, 0), "Winter GT 1985 Racer"
_DEST menuSubtitleImage
CLS , _RGBA32(0, 0, 0, 0)
_FONT 16
_PRINTMODE _KEEPBACKGROUND
COLOR _RGB32(255, 255, 255)
_PRINTSTRING (0, 0), "TEN MEGA PRODUCTIONS | dec2026 | Poznan, PL"
_DEST menuSubtitleShadow
CLS , _RGBA32(0, 0, 0, 0)
_FONT 16
_PRINTMODE _KEEPBACKGROUND
COLOR menuLight
_PRINTSTRING (0, 0), "TEN MEGA PRODUCTIONS | dec2026 | Poznan, PL"
_DEST scr


FOR rankGroup = 1 TO 2
    IF rankGroup = 1 THEN rankLine = "TOP 5km" ELSE rankLine = "TOP 20km"
    topHeader(rankGroup) = _NEWIMAGE(LEN(rankLine) * 8, 16, 32)
    _DEST topHeader(rankGroup)
    CLS , _RGBA32(0, 0, 0, 0)
    _FONT 16
    _PRINTMODE _KEEPBACKGROUND
    COLOR menuInk
    _PRINTSTRING (0, 0), rankLine
NEXT
_DEST scr
CALL LoadTrackScores

' Transparent timer glyph buffer (native 8x16 font, drawn at 2x).
raceClockImage = _NEWIMAGE(256, 16, 32)

' Load the embedded Scandinavian mountain panorama (Layer 1).
RESTORE MountainBackgroundData
CALL LoadMountainBackground

' -------------------------------------------------
' Build a simple procedural roadside-object list.
' All object positions are stored in world space and are
' appended in ascending worldZ order. The depth renderer
' relies on this ordering for efficient far-to-near traversal.
' The renderer can later be replaced by sprite drawing
' without changing this placement data.
' -------------------------------------------------
roadObjectCount = 0

FOR station = 0 TO OBJECT_STATION_COUNT - 1
    ' Roadside marker posts on both sides.
    FOR i = -1 TO 1 STEP 2
        roadObjectCount = roadObjectCount + 1
        roadObjects(roadObjectCount).objectType = OBJECT_MARKER
        roadObjects(roadObjectCount).spriteID = 6
        roadObjects(roadObjectCount).worldZ = OBJECT_START_DISTANCE + station * OBJECT_STATION_SPACING
        roadObjects(roadObjectCount).lateralOffset = SHOULDER_EXTRA * .5
        roadObjects(roadObjectCount).objectHeight = 430
        roadObjects(roadObjectCount).objectWidth = 105
        roadObjects(roadObjectCount).side = i
    NEXT i

    ' v1.7: 30 pairs at 60 stations, 31 at 40 stations (6080 trees).
    ' Depth rows are closely staggered; each tree is independently scattered
    ' across a wider lateral X range to create a natural forest edge.
    IF (station MOD 3) = 1 THEN
        FOR treePair = 1 TO TREE_PAIRS_BASE + ABS(((station \ 3) MOD 5) < 2)
            FOR i = -1 TO 1 STEP 2
                roadObjectCount = roadObjectCount + 1
                roadObjects(roadObjectCount).objectType = OBJECT_TREE
                roadObjects(roadObjectCount).worldZ = OBJECT_START_DISTANCE + station * OBJECT_STATION_SPACING + 45 + (treePair - 1) * 68
                roadObjects(roadObjectCount).lateralOffset = 850 + RND * 10400
                ' Reuse the original NPM tree variety and size distribution.
                treeKind = 1 + INT(RND * 5)
                treeRoll = RND
                treeScale = 1
                IF treeRoll < .3 THEN
                    treeScale = .7
                ELSEIF treeRoll >= .8 THEN
                    treeScale = 1.3
                END IF
                roadObjects(roadObjectCount).objectHeight = 2350 * treeScale
                roadObjects(roadObjectCount).objectWidth = 1050 * treeScale
                roadObjects(roadObjectCount).side = i
                roadObjects(roadObjectCount).spriteID = treeKind
            NEXT i
        NEXT treePair
    END IF
NEXT station

' -------------------------------------------------
' Sort all roadside objects by ascending worldZ.
'
' The tree rows extend across several 700-unit stations,
' so objects are NOT naturally appended in depth order.
' The renderer walks this array backwards while drawing
' far-to-near; Shell sort restores the required ordering.
' -------------------------------------------------
sortGap = INT(roadObjectCount / 2)
DO WHILE sortGap > 0
    FOR sortI = sortGap + 1 TO roadObjectCount
        tempObjectType = roadObjects(sortI).objectType
        tempWorldZ = roadObjects(sortI).worldZ
        tempLateralOffset = roadObjects(sortI).lateralOffset
        tempObjectHeight = roadObjects(sortI).objectHeight
        tempObjectWidth = roadObjects(sortI).objectWidth
        tempObjectSide = roadObjects(sortI).side
        tempSpriteID = roadObjects(sortI).spriteID

        sortJ = sortI
        DO WHILE sortJ > sortGap
            IF roadObjects(sortJ - sortGap).worldZ <= tempWorldZ THEN EXIT DO

            roadObjects(sortJ).objectType = roadObjects(sortJ - sortGap).objectType
            roadObjects(sortJ).worldZ = roadObjects(sortJ - sortGap).worldZ
            roadObjects(sortJ).lateralOffset = roadObjects(sortJ - sortGap).lateralOffset
            roadObjects(sortJ).objectHeight = roadObjects(sortJ - sortGap).objectHeight
            roadObjects(sortJ).objectWidth = roadObjects(sortJ - sortGap).objectWidth
            roadObjects(sortJ).side = roadObjects(sortJ - sortGap).side
            roadObjects(sortJ).spriteID = roadObjects(sortJ - sortGap).spriteID

            sortJ = sortJ - sortGap
        LOOP

        roadObjects(sortJ).objectType = tempObjectType
        roadObjects(sortJ).worldZ = tempWorldZ
        roadObjects(sortJ).lateralOffset = tempLateralOffset
        roadObjects(sortJ).objectHeight = tempObjectHeight
        roadObjects(sortJ).objectWidth = tempObjectWidth
        roadObjects(sortJ).side = tempObjectSide
        roadObjects(sortJ).spriteID = tempSpriteID
    NEXT sortI

    sortGap = INT(sortGap / 2)
LOOP

audioH(0) = _SNDOPEN(_EMBEDDED$("audio0"), "memory")
audioH(2) = _SNDOPEN(_EMBEDDED$("audio2"), "memory")
audioH(3) = _SNDOPEN(_EMBEDDED$("audio3"), "memory")
audioH(4) = _SNDOPEN(_EMBEDDED$("audio4"), "memory")
audioH(5) = _SNDOPEN(_EMBEDDED$("audio5"), "memory")
audioH(6) = _SNDOPEN(_EMBEDDED$("audio6"), "memory")
audioH(7) = _SNDOPEN(_EMBEDDED$("audio7"), "memory")
audioH(8) = _SNDOPEN(_EMBEDDED$("audio8"), "memory")
engineBytes = _EMBEDDED$("audio1")
engineCount = (LEN(engineBytes) - 44) \ 2
engineOutRate = _SNDRATE
IF audioH(0) > 0 THEN
    _SNDVOL audioH(0), MUSIC_MENU_VOL
    _SNDLOOP audioH(0)
END IF
audioLastMode = -1

finishKm = 20
startInMenu = -1
RestartRace:
' Seed each run from local calendar date and fractional seconds since midnight.
raceSeedDate = DATE$
raceSeedSeconds = TIMER(.001)
IF DATE$ <> raceSeedDate THEN raceSeedDate = DATE$: raceSeedSeconds = TIMER(.001)
raceSeedStamp = ((VAL(RIGHT$(raceSeedDate, 4)) * 372# + (VAL(LEFT$(raceSeedDate, 2)) - 1) * 31# + VAL(MID$(raceSeedDate, 4, 2)) - 1) * 86400# + raceSeedSeconds) * 1000#
RANDOMIZE raceSeedStamp - 2147483647# * INT(raceSeedStamp / 2147483647#)
raceTime = 0: newRecord = 0
FOR telemetryIdx = 0 TO 200: raceSpeedLog(telemetryIdx) = 0: NEXT
telemetryNext = 1: telemetryEndKm = 0: telemetryEndSpeed = 0
brakeHeld = 0
travelDistance = 0
gameOver = 0: reason = "": pausedGame = 0: inMenu = startInMenu: startInMenu = 0: menuHelp = 0
explosionTime = 0: blastStarted = 0: smokeCredit = 0
IF wreckImage < -1 THEN _FREEIMAGE wreckImage
wreckImage = 0
FOR fxI = 1 TO SMOKE_COUNT: smokeLife(fxI) = 0: NEXT
FOR fxI = 1 TO FX_COUNT: blastLife(fxI) = 0: NEXT
virtualGear = 1: engineRPM = 0: exhaustTime = 0
skidTime = 0: skidDuration = 0: skidDirection = 0: skidStrength = 0
carVisualAngle = 0: carAnimSlot = 0: elapsed = 0: chickPoints = 0: victoryPending = 0
FOR pickupI = 1 TO PICKUP_COUNT
    IF pickupI = 1 THEN
        pickupZ(pickupI) = (.2 + RND * .8) * WORLD_PER_KM
    ELSE
        pickupZ(pickupI) = (1 + (pickupI - 1) * 4 + RND * 2) * WORLD_PER_KM
    END IF
    IF finishKm = 5 THEN pickupZ(pickupI) = pickupZ(pickupI) / 4
    pickupState(pickupI) = 0
NEXT
pickupReady = 0
speedValue = 0
playerOffset = 0
lateralVelocity = 0
steeringInput = 0
edgeContact = 0
carHP = MAX_CAR_HP
fuel = 100
playerOffset = 900
' Initialize projection before the first frozen menu frame.
    carCollisionHalfWidthPx = _WIDTH(spriteImages(carAnimSlot))
    carCollisionHeightPx = _HEIGHT(spriteImages(carAnimSlot)) * 2

    carContactY = CAR_COLLISION_BOX_BOTTOM_Y
    carPlaneZLow = 1
    carPlaneZHigh = 1000

    FOR solveIter = 1 TO 18
        carPlaneZMid = (carPlaneZLow + carPlaneZHigh) * .5

        carPlaneRoadY = HORIZON_Y + _
            (CAMERA_HEIGHT + RoadHeight#(travelDistance) - RoadHeight#(travelDistance + carPlaneZMid)) * _
            FOCAL_LENGTH / carPlaneZMid

        IF carPlaneRoadY > carContactY THEN
            carPlaneZLow = carPlaneZMid
        ELSE
            carPlaneZHigh = carPlaneZMid
        END IF
    NEXT solveIter

    carPlaneZ = (carPlaneZLow + carPlaneZHigh) * .5
    carPlaneScale = FOCAL_LENGTH / carPlaneZ

previousPlane = carPlaneZ
FOR t = 1 TO TRAFFIC_COUNT
    spawnZ = 1800 + t * 850
    CALL SpawnTraffic(t, spawnZ, trafficKind(), trafficZ(), trafficX(), trafficSpeed(), trafficWidth(), trafficHeight(), trafficHit())
NEXT
IF hudFace(0) >= -1 THEN CALL BuildHudFaces(hudFace(), hudTheme, hudInk)
 gameClock = TIMER(.001)
quitGame = 0
carAnimClock = TIMER
fpsClock = TIMER
frameCount = 0
fpsValue = 0

DO
    nowClock = TIMER(.001)
    frameStep = nowClock - gameClock
    IF frameStep < 0 THEN frameStep = frameStep + 86400
    gameClock = nowClock
    raceDelta = frameStep
    IF frameStep > .05 THEN frameStep = .05
    IF pausedGame OR inMenu THEN frameStep = 0
    hudDown = (_KEYDOWN(ASC("h")) OR _KEYDOWN(ASC("H")))
    IF hudDown AND NOT hudHeld THEN
        hudTheme = (hudTheme + 1) MOD 4
        CALL BuildHudFaces(hudFace(), hudTheme, hudInk)
    END IF
    hudHeld = hudDown
    IF gameOver = 0 AND pausedGame = 0 AND inMenu = 0 THEN
    raceTime = raceTime + raceDelta
    elapsed = elapsed + frameStep
    cratePulseFrame = INT((.5 - .5 * COS(12.566370614359172# * (elapsed - INT(elapsed)))) * 3 + .5)
    previousDistance = travelDistance
    telemetryOldSpeed = speedValue
    ' _LIMIT 60 removed for uncapped performance testing

    ' -------------------------
    ' Longitudinal driving physics
    ' -------------------------
    IF _KEYDOWN(18432) OR _KEYDOWN(ASC("w")) OR _KEYDOWN(ASC("W")) THEN
        speedValue = speedValue + ENGINE_ACCELERATION / (GEAR_TIME_FACTOR ^ (virtualGear - 1)) * frameStep
    ELSEIF _KEYDOWN(20480) OR _KEYDOWN(ASC("s")) OR _KEYDOWN(ASC("S")) THEN
        speedValue = speedValue - BRAKE_DECELERATION * frameStep
    ELSE
        ' Rolling resistance gradually reduces speed when coasting.
        IF speedValue > 0 THEN
            speedValue = speedValue - ROLLING_RESISTANCE * frameStep
        END IF
    END IF

    brakeNow = (_KEYDOWN(20480) OR _KEYDOWN(ASC("s")) OR _KEYDOWN(ASC("S"))) AND (speedValue > MAX_SPEED * .15)
    IF brakeNow AND NOT brakeHeld THEN CALL PlayWgtFx(3)
    brakeHeld = brakeNow
    IF speedValue < 0 THEN speedValue = 0
    IF speedValue > MAX_SPEED THEN speedValue = MAX_SPEED

    ' -------------------------
    ' Steering input
    ' -------------------------
    steeringInput = 0

    IF _KEYDOWN(19200) OR _KEYDOWN(ASC("a")) OR _KEYDOWN(ASC("A")) THEN
        steeringInput = steeringInput - 1
    END IF
    IF _KEYDOWN(19712) OR _KEYDOWN(ASC("d")) OR _KEYDOWN(ASC("D")) THEN
        steeringInput = steeringInput + 1
    END IF

    ' -------------------------
    ' Lateral dynamics
    ' -------------------------
    ' Calculate signed road curvature at the player's position.
    curveCurvature = RoadCurvature#(travelDistance + CURVE_PHASE)

    ' Centrifugal acceleration points outward from the bend.
    ' Positive road curvature means a right-hand bend.
    curveLateralAcceleration = -speedValue * speedValue * curveCurvature * CURVE_FORCE_SCALE

    ' Steering authority depends on forward speed:
    ' a stationary car cannot move sideways just because A/D is held.
    IF speedValue <= 1 THEN
        steeringSpeedFactor = 0
        lateralVelocity = 0
    ELSE
        ' Keep useful steering response at low speed, scaling up
        ' smoothly to full authority at maximum speed.
        steeringSpeedFactor = .25 + .75 * (speedValue / MAX_SPEED)
        IF steeringSpeedFactor > 1 THEN steeringSpeedFactor = 1
    END IF

    ' Steering acceleration and lateral speed cap doubled from v1.7.
    grip = 1: skidRatio = 0
    IF skidTime > 0 AND skidDuration > 0 THEN
        skidRatio = skidTime / skidDuration
        grip = 1 - .75 * skidRatio
    END IF
    lateralAcceleration = steeringInput * STEERING_ACCELERATION * steeringSpeedFactor * grip + curveLateralAcceleration
    IF speedValue > 1 THEN lateralAcceleration = lateralAcceleration + skidDirection * 4200 * skidStrength * skidRatio * speedValue / MAX_SPEED

    lateralVelocity = lateralVelocity + lateralAcceleration * frameStep
    lateralVelocity = lateralVelocity * (1 - LATERAL_DRAG * (.35 + .65 * grip) * frameStep)

    IF lateralVelocity > MAX_LATERAL_SPEED THEN lateralVelocity = MAX_LATERAL_SPEED
    IF lateralVelocity < -MAX_LATERAL_SPEED THEN lateralVelocity = -MAX_LATERAL_SPEED

    ' No lateral movement is possible at standstill.
    IF speedValue <= 1 THEN lateralVelocity = 0

    playerOffset = playerOffset + lateralVelocity * frameStep

    ' -------------------------
    ' Projected left/right road-boundary checks
    ' -------------------------
    ' The active car collision box is measured in SCREEN pixels, while road width
    ' is expressed in WORLD units. Find the road depth that projects onto
    ' the bottom edge of the collision box, including the current hill profile.
    carAnimNow = TIMER
    carAnimDT = carAnimNow - carAnimClock
    IF carAnimDT < 0 THEN carAnimDT = carAnimDT + 86400
    carAnimClock = carAnimNow
    IF carAnimDT > .1 THEN carAnimDT = .1
    carVisualTarget = steeringInput * 15 * grip + skidDirection * 15 * skidRatio
    IF carVisualTarget > 15 THEN carVisualTarget = 15
    IF carVisualTarget < -15 THEN carVisualTarget = -15
    IF speedValue <= 1 THEN carVisualTarget = 0
    carAnimRate = 15 / .15
    IF carVisualTarget = 0 THEN carAnimRate = 15 / .2
    IF carVisualAngle < carVisualTarget THEN
        carVisualAngle = carVisualAngle + carAnimRate * carAnimDT
        IF carVisualAngle > carVisualTarget THEN carVisualAngle = carVisualTarget
    ELSEIF carVisualAngle > carVisualTarget THEN
        carVisualAngle = carVisualAngle - carAnimRate * carAnimDT
        IF carVisualAngle < carVisualTarget THEN carVisualAngle = carVisualTarget
    END IF
    SELECT CASE carVisualAngle
        CASE IS < -12.5: carAnimSlot = 7
        CASE IS < -7.5: carAnimSlot = 8
        CASE IS < -2.5: carAnimSlot = 9
        CASE IS < 2.5: carAnimSlot = 0
        CASE IS < 7.5: carAnimSlot = 10
        CASE IS < 12.5: carAnimSlot = 11
        CASE ELSE: carAnimSlot = 12
    END SELECT
    carCollisionHalfWidthPx = _WIDTH(spriteImages(carAnimSlot))
    carCollisionHeightPx = _HEIGHT(spriteImages(carAnimSlot)) * 2

    carContactY = CAR_COLLISION_BOX_BOTTOM_Y
    carPlaneZLow = 1
    carPlaneZHigh = 1000

    FOR solveIter = 1 TO 18
        carPlaneZMid = (carPlaneZLow + carPlaneZHigh) * .5

        carPlaneRoadY = HORIZON_Y + _
            (CAMERA_HEIGHT + RoadHeight#(travelDistance) - RoadHeight#(travelDistance + carPlaneZMid)) * _
            FOCAL_LENGTH / carPlaneZMid

        IF carPlaneRoadY > carContactY THEN
            carPlaneZLow = carPlaneZMid
        ELSE
            carPlaneZHigh = carPlaneZMid
        END IF
    NEXT solveIter

    carPlaneZ = (carPlaneZLow + carPlaneZHigh) * .5
    carPlaneScale = FOCAL_LENGTH / carPlaneZ

    ' Road centreline may already have shifted laterally between the
    ' camera reference point and the car's projected contact plane.
    carPlaneRoadX = RoadOffset#(travelDistance + CURVE_PHASE + carPlaneZ)
    carPlaneBaseOffset = carPlaneRoadX - RoadOffset#(travelDistance + CURVE_PHASE)

    ' Convert the visible collision-box half-width from pixels to world units
    ' at this exact depth. This removes the old fixed-width perspective margin.
    carHalfWidthWorld = carCollisionHalfWidthPx / carPlaneScale

    ' Calculate independent left/right limits from the OUTER edge
    ' of the white/red strip, using the road centre at the car plane.
    rightPlayerLimit = carPlaneBaseOffset + STRIP_OUTER_HALF_WIDTH - carHalfWidthWorld
    leftPlayerLimit = carPlaneBaseOffset - STRIP_OUTER_HALF_WIDTH + carHalfWidthWorld

    ' Calculate the car's two world-space sides at the current position.
    carLeftEdge = playerOffset - carHalfWidthWorld
    carRightEdge = playerOffset + carHalfWidthWorld

    ' Hard boundary: the collision box may enter the striped area,
    ' but it cannot cross the strip's outer edge.
    IF playerOffset > rightPlayerLimit THEN
        playerOffset = rightPlayerLimit
        IF lateralVelocity > 0 THEN lateralVelocity = 0
    END IF

    IF playerOffset < leftPlayerLimit THEN
        playerOffset = leftPlayerLimit
        IF lateralVelocity < 0 THEN lateralVelocity = 0
    END IF

    ' Recalculate both sides after clamping.
    carLeftEdge = playerOffset - carHalfWidthWorld
    carRightEdge = playerOffset + carHalfWidthWorld

    ' -------------------------
    ' White/red strip contact
    ' -------------------------
    ' Braking starts at the INNER edge of the strip (asphalt edge).
    ' The hard clamp above protects the OUTER edge of the strip.
    leftEdgeContact = 0
    rightEdgeContact = 0

    IF carRightEdge >= carPlaneBaseOffset + STRIP_INNER_HALF_WIDTH THEN
        rightEdgeContact = -1
    END IF

    IF carLeftEdge <= carPlaneBaseOffset - STRIP_INNER_HALF_WIDTH THEN
        leftEdgeContact = -1
    END IF

    edgeContact = 0
    IF leftEdgeContact OR rightEdgeContact THEN
        edgeContact = -1

        ' Double braking while any part of the car overlaps the strip.
        speedValue = speedValue - EDGE_LINE_BRAKING * frameStep
        IF speedValue < 0 THEN speedValue = 0
    END IF

    IF edgeContact AND speedValue > 0 THEN carHP = carHP - EDGE_DAMAGE_PER_SECOND * frameStep
    IF skidTime > 0 THEN
        skidTime = skidTime - frameStep
        IF skidTime < 0 THEN skidTime = 0
    END IF

    ' Move along the road.
    travelDistance = travelDistance + speedValue * frameStep
    ' RTS: sample at exact 100 m thresholds, before instantaneous traffic impacts.
    IF travelDistance > previousDistance THEN
        DO WHILE telemetryNext <= finishKm * 10
            telemetryTarget = telemetryNext * (WORLD_PER_KM / 10#)
            IF telemetryTarget > travelDistance THEN EXIT DO
            telemetryFrac = (telemetryTarget - previousDistance) / (travelDistance - previousDistance)
            raceSpeedLog(telemetryNext) = (telemetryOldSpeed + (speedValue - telemetryOldSpeed) * telemetryFrac) * 200 / MAX_SPEED
            telemetryNext = telemetryNext + 1
        LOOP
    END IF
    telemetryEndKm = travelDistance / WORLD_PER_KM
    IF telemetryEndKm > finishKm THEN telemetryEndKm = finishKm
    telemetryEndSpeed = speedValue * 200 / MAX_SPEED
    fuel = fuel - (FUEL_IDLE + FUEL_SPEED * (speedValue / MAX_SPEED) ^ 2) * frameStep
    FOR t = 1 TO TRAFFIC_COUNT
        IF trafficKind(t) = 1 OR trafficKind(t) = 2 THEN
            trafficWidth(t) = 264 / carPlaneScale
            trafficHeight(t) = trafficWidth(t) * _HEIGHT(npcImages(npcModel(t))) / 132
        END IF
        oldGap = trafficZ(t) - previousDistance - previousPlane
        trafficZ(t) = trafficZ(t) + trafficSpeed(t) * frameStep
        newGap = trafficZ(t) - travelDistance - carPlaneZ
        IF trafficKind(t) = 3 THEN
            ' Start only near the player; latch the animation once triggered.
            IF deerAge(t) > 0 OR (newGap >= 0 AND newGap <= 350 + speedValue * 2.8) THEN
                IF deerAge(t) < 1.4 AND deerAge(t) + frameStep >= 1.4 THEN CALL PlayWgtFx(8)
                deerAge(t) = deerAge(t) + frameStep
            END IF
            IF deerAge(t) >= 2.2 AND trafficX(t) > -2600 THEN trafficX(t) = trafficX(t) + deerDir(t) * 650 * frameStep
            IF deerAge(t) >= 1.4 AND dungHit(t) = 0 AND oldGap >= -35 AND newGap <= 35 THEN
                dungX = RoadOffset#(trafficZ(t) + CURVE_PHASE) - RoadOffset#(travelDistance + CURVE_PHASE) + deerOrigin(t) + 230
                IF ABS(dungX - playerOffset) < carHalfWidthWorld + 125 THEN
                    dungHit(t) = -1
                    skidStrength = speedValue / MAX_SPEED
                    skidDuration = 1.6 * skidStrength
                    IF skidDuration < .15 THEN skidDuration = .15
                    skidTime = skidDuration
                    skidDirection = 1
                    IF RND < .5 THEN skidDirection = -1
                END IF
            END IF
        END IF
        hitX = RoadOffset#(trafficZ(t) + CURVE_PHASE) - RoadOffset#(travelDistance + CURVE_PHASE) + trafficX(t)
        IF trafficHit(t) = 0 AND oldGap >= -35 AND newGap <= 35 THEN
            IF ABS(hitX - playerOffset) < carHalfWidthWorld + trafficWidth(t) / 2 THEN
                trafficHit(t) = -1
                SELECT CASE trafficKind(t)
                    CASE 1
                        CALL PlayWgtFx(4)
                        damage = 5 + 25 * ABS(speedValue - trafficSpeed(t)) / MAX_SPEED
                        IF damage > 30 THEN damage = 30
                        carHP = carHP - damage
                        speedValue = 0
                    CASE 2
                        CALL PlayWgtFx(4)
                        gameOver = -1: reason = "Head-on collision": carHP = 0: explosionTime = BLAST_DURATION
                    CASE 3
                        CALL PlayWgtFx(4)
                        carHP = carHP - 20: speedValue = speedValue * .4
                    CASE 4
                        CALL PlayWgtFx(6)
                        carHP = carHP + 25
                    CASE 5
                        CALL PlayWgtFx(6)
                        fuel = fuel + 25
                    CASE 6
                        skidStrength = speedValue / MAX_SPEED
                    skidDuration = 1.6 * skidStrength
                    IF skidDuration < .15 THEN skidDuration = .15
                    skidTime = skidDuration
                    skidDirection = 1
                    IF RND < .5 THEN skidDirection = -1
                END SELECT
            END IF
        END IF
        IF gameOver THEN EXIT FOR
        IF newGap < -100 OR trafficZ(t) - travelDistance > 22000 THEN
            spawnZ = travelDistance + 10500 + RND * 5000
            CALL SpawnTraffic(t, spawnZ, trafficKind(), trafficZ(), trafficX(), trafficSpeed(), trafficWidth(), trafficHeight(), trafficHit())
        END IF
    NEXT
    previousPlane = carPlaneZ
    IF carHP > 100 THEN carHP = 100
    IF fuel > 100 THEN fuel = 100
    IF carHP <= 0 THEN
        carHP = 0
        IF gameOver = 0 THEN gameOver = -1: reason = "Vehicle destroyed": explosionTime = BLAST_DURATION
    END IF
    IF fuel <= 0 THEN
        fuel = 0
        IF gameOver = 0 THEN gameOver = -1: reason = "Out of fuel": speedValue = 0
    END IF
    IF gameOver = 0 AND travelDistance >= finishKm * WORLD_PER_KM THEN
        travelDistance = finishKm * WORLD_PER_KM
        gameOver = 1: reason = "FINISH"
        CALL SaveTrackScore(finishKm, raceTime, chickPoints, newRecord)
        IF chickPoints = 5 THEN victoryPending = -1 ELSE CALL PlayWgtFx(7)
    END IF
    END IF
    ' Virtual gearbox: gear-dependent acceleration, 5 km/h downshift hysteresis.
    roadKmh = speedValue / MAX_SPEED * 200
    IF exhaustTime > 0 THEN exhaustTime = exhaustTime - frameStep
    IF gameOver = 0 THEN
        DO WHILE virtualGear < 5 AND roadKmh >= virtualGear * 40
            virtualGear = virtualGear + 1
            exhaustTime = .15
            IF inMenu = 0 AND pausedGame = 0 THEN CALL PlayWgtFx(2)
        LOOP
        DO WHILE virtualGear > 1 AND roadKmh < (virtualGear - 1) * 40 - 5
            virtualGear = virtualGear - 1
        LOOP
        IF virtualGear = 1 THEN
            rpmTarget = roadKmh * 125
        ELSE
            rpmTarget = 1000 + (roadKmh - (virtualGear - 1) * 40) * 100
        END IF
        IF rpmTarget < 0 THEN rpmTarget = 0
        IF rpmTarget > 5000 THEN rpmTarget = 5000
    ELSE
        rpmTarget = 0: exhaustTime = 0
    END IF
    engineRPM = engineRPM + (rpmTarget - engineRPM) * (1 - EXP(-frameStep / .15))
    ' Procedural FX update, fixed-size particle pools.
    IF carHP < 75 THEN
        smokeDamage = (75 - carHP) / 75
        smokeCredit = smokeCredit + (8 + 65 * smokeDamage) * frameStep
        DO WHILE smokeCredit >= 1
            smokeCredit = smokeCredit - 1
            fxCursor = fxCursor MOD SMOKE_COUNT + 1
            smokeX(fxCursor) = SCREEN_W / 2 + (RND - .5) * 55 + carVisualAngle * 1.5
            smokeY(fxCursor) = CAR_COLLISION_BOX_BOTTOM_Y - carCollisionHeightPx / 2
            smokeMax(fxCursor) = 1.15 + RND * 1.05
            smokeLife(fxCursor) = smokeMax(fxCursor)
            smokeVX(fxCursor) = (RND - .5) * 65
            smokeVY(fxCursor) = -65 - RND * 65
            smokeSize(fxCursor) = 5 + RND * 8 + 9 * smokeDamage
            smokeShade(fxCursor) = 30 - 30 * smokeDamage + RND * 8
        LOOP
    ELSE
        smokeCredit = 0
    END IF
    IF explosionTime > 0 AND blastStarted = 0 THEN
        blastStarted = -1
        CALL PlayWgtFx(5)
        ' Generate a single charred copy of the current pose, once per crash.
        wreckSlot = carAnimSlot
        wreckImage = _NEWIMAGE(_WIDTH(spriteImages(wreckSlot)), _HEIGHT(spriteImages(wreckSlot)), 32)
        _SOURCE spriteImages(wreckSlot)
        _DEST wreckImage
        CLS , _RGBA32(0, 0, 0, 0)
        _DONTBLEND
        FOR wreckY = 0 TO _HEIGHT(wreckImage) - 1
            FOR wreckX = 0 TO _WIDTH(wreckImage) - 1
                wreckPixel = POINT(wreckX, wreckY)
                IF _ALPHA32(wreckPixel) > 0 THEN
                    wreckGray = INT(.22 * (.299 * _RED32(wreckPixel) + .587 * _GREEN32(wreckPixel) + .114 * _BLUE32(wreckPixel)))
                    PSET (wreckX, wreckY), _RGBA32(wreckGray, wreckGray, wreckGray, _ALPHA32(wreckPixel))
                END IF
            NEXT wreckX
        NEXT wreckY
        _BLEND
        _DEST scr
        _SOURCE scr
        FOR fxI = 1 TO FX_COUNT
            blastAngle = RND * 6.283185307
            blastSpeed = 35 + RND * 230
            blastX(fxI) = SCREEN_W / 2 + (RND - .5) * 65
            blastY(fxI) = CAR_COLLISION_BOX_BOTTOM_Y - carCollisionHeightPx / 2
            blastVX(fxI) = COS(blastAngle) * blastSpeed
            blastVY(fxI) = SIN(blastAngle) * blastSpeed - 65
            blastMax(fxI) = .45 + RND * .9
            blastLife(fxI) = blastMax(fxI)
            blastSize(fxI) = 5 + RND * 17
        NEXT
    END IF
    FOR fxI = 1 TO SMOKE_COUNT
        IF smokeLife(fxI) > 0 THEN
            smokeLife(fxI) = smokeLife(fxI) - frameStep
            smokeX(fxI) = smokeX(fxI) + smokeVX(fxI) * frameStep
            smokeY(fxI) = smokeY(fxI) + smokeVY(fxI) * frameStep
        END IF
    NEXT
    FOR fxI = 1 TO FX_COUNT
        IF blastLife(fxI) > 0 THEN
            blastLife(fxI) = blastLife(fxI) - frameStep
            blastX(fxI) = blastX(fxI) + blastVX(fxI) * frameStep
            blastY(fxI) = blastY(fxI) + blastVY(fxI) * frameStep
            blastVY(fxI) = blastVY(fxI) + 100 * frameStep
        END IF
    NEXT
    pickupReady = 0
    pickupNearby = 0
    IF gameOver = 0 AND pausedGame = 0 AND inMenu = 0 THEN
        FOR pickupI = 1 TO PICKUP_COUNT
            IF pickupState(pickupI) = 0 THEN
                pickupGap = pickupZ(pickupI) - travelDistance - carPlaneZ
                IF pickupGap < -PICKUP_RANGE THEN
                    pickupState(pickupI) = 2
                ELSEIF pickupGap <= PICKUP_WARNING THEN
                    pickupNearby = pickupI
                    IF ABS(pickupGap) <= PICKUP_RANGE AND roadKmh <= 5 AND playerOffset - carPlaneBaseOffset >= ROAD_HALF_WIDTH * .25 THEN pickupReady = pickupI
                END IF
            END IF
        NEXT
    END IF
    pickupAnim = INT(elapsed * 4) MOD 4
    IF pickupAnim = 3 THEN pickupAnim = 1
    phase = travelDistance - INT(travelDistance / SEGMENT_LENGTH) * SEGMENT_LENGTH

    ' Camera follows the road centre and road elevation.
    cameraWorldX = RoadOffset#(travelDistance + CURVE_PHASE)
    cameraRoadHeight = RoadHeight#(travelDistance)

    ' -------------------------
     ' Background and horizon
    ' -------------------------
    CLS , skyColor
    LINE (0, HORIZON_Y)-(SCREEN_W - 1, SCREEN_H), grassColor, BF

    ' Layer 1: 640x90 source, 1280x180 display.
    horizonRoadSlope = (RoadOffset#(travelDistance + CURVE_PHASE + 50) - RoadOffset#(travelDistance + CURVE_PHASE - 50)) / 100
    horizonRoadHeading = ATN(horizonRoadSlope)
    horizonOffset = -horizonRoadHeading * 8
    horizonOffset = horizonOffset - INT(horizonOffset / 1280) * 1280
    horizonDrawX = -CLNG(horizonOffset)
    _PUTIMAGE (horizonDrawX, HORIZON_Y - 180)-(horizonDrawX + 1279, HORIZON_Y - 1), mountainImage
    _PUTIMAGE (horizonDrawX + 1280, HORIZON_Y - 180)-(horizonDrawX + 2559, HORIZON_Y - 1), mountainImage

    ' -------------------------
     ' Road: 100 perspective segments
     ' Draw segments from farthest to nearest.
     ' Road centre is calculated from the road position function.
    ' -------------------------
    ' The object list is generated in ascending worldZ order.
    ' A reverse pointer lets us process each visible object once,
    ' in the same far-to-near order as the road segments.
    sceneryCycle = INT(travelDistance / 210000) * 210000
    objectIndex = roadObjectCount

    FOR i = SEGMENT_COUNT - 1 TO 0 STEP -1

        zNear = (i + 1) * SEGMENT_LENGTH - phase
        zFar = zNear + SEGMENT_LENGTH

        IF zNear < 1 THEN zNear = 1

        roadHeightNear = RoadHeight#(travelDistance + zNear)
        roadHeightFar = RoadHeight#(travelDistance + zFar)

        ' Relative vertical distance from the camera to each road segment.
        verticalNear = CAMERA_HEIGHT + cameraRoadHeight - roadHeightNear
        verticalFar = CAMERA_HEIGHT + cameraRoadHeight - roadHeightFar

        yNear = HORIZON_Y + (verticalNear * FOCAL_LENGTH) / zNear
        yFar = HORIZON_Y + (verticalFar * FOCAL_LENGTH) / zFar

        roadWorldNear = RoadOffset#(travelDistance + CURVE_PHASE + zNear)
        roadWorldFar = RoadOffset#(travelDistance + CURVE_PHASE + zFar)

        ' Project road centre relative to the camera position.
        roadCenterNear = SCREEN_W / 2 + (roadWorldNear - cameraWorldX - playerOffset) * FOCAL_LENGTH / zNear
        roadCenterFar = SCREEN_W / 2 + (roadWorldFar - cameraWorldX - playerOffset) * FOCAL_LENGTH / zFar

        roadHalfNear = ROAD_HALF_WIDTH * FOCAL_LENGTH / zNear
        roadHalfFar = ROAD_HALF_WIDTH * FOCAL_LENGTH / zFar

        shoulderNear = (ROAD_HALF_WIDTH + SHOULDER_EXTRA) * FOCAL_LENGTH / zNear
        shoulderFar = (ROAD_HALF_WIDTH + SHOULDER_EXTRA) * FOCAL_LENGTH / zFar

        segNo = i + INT(travelDistance / SEGMENT_LENGTH)
        stripeNo = segNo MOD 2

        ' -------------------------------------------------
        ' Earth slopes between the road shoulder and terrain.
        '
        ' Terrain elevation is zero. If the road is above it,
        ' the polygons form embankments; if below it, they
        ' form cut slopes. The camera remains unchanged.
        ' -------------------------------------------------
        groundYNear = HORIZON_Y + ((CAMERA_HEIGHT + cameraRoadHeight) * FOCAL_LENGTH) / zNear
        groundYFar = HORIZON_Y + ((CAMERA_HEIGHT + cameraRoadHeight) * FOCAL_LENGTH) / zFar

        slopeRunNear = ABS(roadHeightNear) * SLOPE_RATIO
        slopeRunFar = ABS(roadHeightFar) * SLOPE_RATIO

        slopeWidthNear = slopeRunNear * FOCAL_LENGTH / zNear
        slopeWidthFar = slopeRunFar * FOCAL_LENGTH / zFar

        IF slopeRunNear > 1 OR slopeRunFar > 1 THEN
            IF stripeNo = 0 THEN
                ' Left slope.
                CALL FillQuad(roadCenterFar - shoulderFar, yFar, _
                              roadCenterFar - shoulderFar - slopeWidthFar, groundYFar, _
                              roadCenterNear - shoulderNear - slopeWidthNear, groundYNear, _
                              roadCenterNear - shoulderNear, yNear, embankmentColorA)

                ' Right slope.
                CALL FillQuad(roadCenterFar + shoulderFar, yFar, _
                              roadCenterFar + shoulderFar + slopeWidthFar, groundYFar, _
                              roadCenterNear + shoulderNear + slopeWidthNear, groundYNear, _
                              roadCenterNear + shoulderNear, yNear, embankmentColorA)
            ELSE
                ' Slight alternating shade helps distinguish segments.
                CALL FillQuad(roadCenterFar - shoulderFar, yFar, _
                              roadCenterFar - shoulderFar - slopeWidthFar, groundYFar, _
                              roadCenterNear - shoulderNear - slopeWidthNear, groundYNear, _
                              roadCenterNear - shoulderNear, yNear, embankmentColorB)

                CALL FillQuad(roadCenterFar + shoulderFar, yFar, _
                              roadCenterFar + shoulderFar + slopeWidthFar, groundYFar, _
                              roadCenterNear + shoulderNear + slopeWidthNear, groundYNear, _
                              roadCenterNear + shoulderNear, yNear, embankmentColorB)
            END IF
        END IF

        ' Shoulder / outer strip.
        IF stripeNo = 0 THEN
            CALL FillTrapezoid(roadCenterFar - shoulderFar, yFar, roadCenterFar + shoulderFar, yFar, roadCenterNear + shoulderNear, yNear, roadCenterNear - shoulderNear, yNear, shoulderColorA)
        ELSE
            CALL FillTrapezoid(roadCenterFar - shoulderFar, yFar, roadCenterFar + shoulderFar, yFar, roadCenterNear + shoulderNear, yNear, roadCenterNear - shoulderNear, yNear, shoulderColorB)
        END IF

        ' Road surface.
        IF stripeNo = 0 THEN
            CALL FillTrapezoid(roadCenterFar - roadHalfFar, yFar, roadCenterFar + roadHalfFar, yFar, roadCenterNear + roadHalfNear, yNear, roadCenterNear - roadHalfNear, yNear, roadColorA)
        ELSE
            CALL FillTrapezoid(roadCenterFar - roadHalfFar, yFar, roadCenterFar + roadHalfFar, yFar, roadCenterNear + roadHalfNear, yNear, roadCenterNear - roadHalfNear, yNear, roadColorB)
        END IF

        ' CPS zone: clip to the exact world interval, then project within this slice.
        FOR pickupI = 1 TO PICKUP_COUNT
            IF pickupState(pickupI) = 0 THEN
                zoneNear = pickupZ(pickupI) - travelDistance - PICKUP_RANGE
                zoneFar = pickupZ(pickupI) - travelDistance + PICKUP_RANGE
                IF zoneNear < zNear THEN zoneNear = zNear
                IF zoneFar > zFar THEN zoneFar = zFar
                IF zoneFar > zoneNear THEN
                    zoneT0 = (zoneNear - zNear) / (zFar - zNear)
                    zoneT1 = (zoneFar - zNear) / (zFar - zNear)
                    zoneX0 = roadCenterNear + (roadCenterFar - roadCenterNear) * zoneT0
                    zoneX1 = roadCenterNear + (roadCenterFar - roadCenterNear) * zoneT1
                    zoneY0 = yNear + (yFar - yNear) * zoneT0
                    zoneY1 = yNear + (yFar - yNear) * zoneT1
                    zoneW0 = roadHalfNear + (roadHalfFar - roadHalfNear) * zoneT0
                    zoneW1 = roadHalfNear + (roadHalfFar - roadHalfNear) * zoneT1
                    IF stripeNo = 0 THEN zoneColor = roadColorA ELSE zoneColor = roadColorB
                    zoneColor = _RGB32((_RED32(zoneColor) + _RED32(hudInk)) / 2, (_GREEN32(zoneColor) + _GREEN32(hudInk)) / 2, (_BLUE32(zoneColor) + _BLUE32(hudInk)) / 2)
                    CALL FillTrapezoid(zoneX1, zoneY1, zoneX1 + zoneW1, zoneY1, zoneX0 + zoneW0, zoneY0, zoneX0, zoneY0, zoneColor)
                END IF
            END IF
        NEXT

        ' Dashed centre line.
        IF (segNo MOD 6) < 3 THEN
            CALL FillTrapezoid(roadCenterFar - 14 * FOCAL_LENGTH / zFar, yFar, roadCenterFar + 14 * FOCAL_LENGTH / zFar, yFar, roadCenterNear + 14 * FOCAL_LENGTH / zNear, yNear, roadCenterNear - 14 * FOCAL_LENGTH / zNear, yNear, whiteColor)
        END IF

        ' -------------------------------------------------
        ' Depth-sorted roadside-object rendering.
        '
        ' The object array is sorted by ascending worldZ.
        ' Move the reverse pointer past objects beyond this
        ' slice, then draw only objects belonging to this slice.
        '
        ' Painter's algorithm:
        '   1. Draw this far road/shoulder/embankment slice.
        '   2. Draw objects at this depth.
        '   3. Continue toward the player.
        '
        ' Nearer road and embankment polygons are therefore
        ' drawn later and naturally cover farther objects
        ' wherever their screen-space polygons overlap.
        ' -------------------------------------------------
        DO WHILE objectIndex >= 1
            IF (roadObjects(objectIndex).worldZ + sceneryCycle) >= travelDistance + zFar THEN
                objectIndex = objectIndex - 1
            ELSE
                EXIT DO
            END IF
        LOOP

        DO WHILE objectIndex >= 1
            IF (roadObjects(objectIndex).worldZ + sceneryCycle) >= travelDistance + zNear THEN
                objectZ = (roadObjects(objectIndex).worldZ + sceneryCycle) - travelDistance

                objectRoadHeight = RoadHeight#((roadObjects(objectIndex).worldZ + sceneryCycle))
                objectRoadX = RoadOffset#((roadObjects(objectIndex).worldZ + sceneryCycle) + CURVE_PHASE)

                IF roadObjects(objectIndex).objectType = OBJECT_TREE THEN
                    ' Trees stand on the flat terrain beyond the foot of the slope.
                    objectSlopeRun = ABS(objectRoadHeight) * SLOPE_RATIO
                    objectBaseHeight = 0
                    objectWorldX = objectRoadX + roadObjects(objectIndex).side * (ROAD_HALF_WIDTH + SHOULDER_EXTRA + objectSlopeRun + roadObjects(objectIndex).lateralOffset)
                ELSE
                    ' Marker posts stand on the road shoulder elevation.
                    objectBaseHeight = objectRoadHeight
                    objectWorldX = objectRoadX + roadObjects(objectIndex).side * (ROAD_HALF_WIDTH + roadObjects(objectIndex).lateralOffset)
                END IF

                objectScreenX = SCREEN_W / 2 + (objectWorldX - cameraWorldX - playerOffset) * FOCAL_LENGTH / objectZ
                objectBaseY = HORIZON_Y + (CAMERA_HEIGHT + cameraRoadHeight - objectBaseHeight) * FOCAL_LENGTH / objectZ
                objectScale = FOCAL_LENGTH / objectZ

                CALL DrawRoadsideObject(roadObjects(objectIndex).spriteID, objectScreenX, objectBaseY, roadObjects(objectIndex).objectWidth * objectScale, roadObjects(objectIndex).objectHeight * objectScale, roadObjects(objectIndex).objectWidth * .35 * objectScale)

                objectIndex = objectIndex - 1
            ELSE
                EXIT DO
            END IF
        LOOP
        FOR t = 1 TO TRAFFIC_COUNT
            tz = trafficZ(t) - travelDistance
            IF tz >= zNear AND tz < zFar THEN
                IF trafficKind(t) = 3 AND deerAge(t) >= 1.4 AND dungHit(t) = 0 THEN
                    dungScreenX = SCREEN_W / 2 + (RoadOffset#(trafficZ(t) + CURVE_PHASE) + deerOrigin(t) + 230 - cameraWorldX - playerOffset) * FOCAL_LENGTH / tz
                    ty = HORIZON_Y + (CAMERA_HEIGHT + cameraRoadHeight - RoadHeight#(trafficZ(t))) * FOCAL_LENGTH / tz
                    CALL DrawSprite(dungImage, dungScreenX, ty, 250 * FOCAL_LENGTH / tz, 100 * FOCAL_LENGTH / tz)
                END IF
            END IF
            IF tz >= zNear AND tz < zFar AND trafficHit(t) = 0 THEN
                tx = SCREEN_W / 2 + (RoadOffset#(trafficZ(t) + CURVE_PHASE) + trafficX(t) - cameraWorldX - playerOffset) * FOCAL_LENGTH / tz
                ty = HORIZON_Y + (CAMERA_HEIGHT + cameraRoadHeight - RoadHeight#(trafficZ(t))) * FOCAL_LENGTH / tz
                SELECT CASE trafficKind(t)
                    CASE 1: trafficColor = _RGB32(45, 110, 220)
                    CASE 2: trafficColor = _RGB32(220, 100, 35)
                    CASE 3: trafficColor = _RGB32(140, 95, 55)
                    CASE 4: trafficColor = _RGB32(45, 190, 75)
                    CASE 5: trafficColor = _RGB32(230, 200, 45)
                    CASE 6: trafficColor = _RGB32(85, 55, 30)
                END SELECT
                IF ABS(tx - SCREEN_W / 2) < SCREEN_W AND ty < SCREEN_H + 300 THEN
                    IF trafficKind(t) = 4 OR trafficKind(t) = 5 THEN
                        CALL DrawSprite(crateImages(trafficKind(t), cratePulseFrame), tx, ty, trafficWidth(t) * FOCAL_LENGTH / tz, trafficHeight(t) * FOCAL_LENGTH / tz)
                    ELSEIF trafficKind(t) = 1 OR trafficKind(t) = 2 THEN
                        npcSlot = npcModel(t)
                        IF trafficKind(t) = 1 THEN npcSlot = npcSlot + 4
                        CALL DrawSprite(npcImages(npcSlot), tx, ty, 264 / carPlaneScale * FOCAL_LENGTH / tz, 2 * _HEIGHT(npcImages(npcSlot)) / carPlaneScale * FOCAL_LENGTH / tz)
                    ELSEIF trafficKind(t) = 3 THEN
                        deerFrame = 0
                        IF deerAge(t) >= .5 THEN deerFrame = 1
                        IF deerAge(t) >= 1 THEN deerFrame = 2
                        IF deerAge(t) >= 1.4 THEN deerFrame = 3
                        IF deerAge(t) >= 1.9 THEN deerFrame = 4
                        IF ABS(trafficX(t)) < 2400 THEN CALL DrawSprite(deerImages(deerFrame), tx, ty, trafficWidth(t) * FOCAL_LENGTH / tz, trafficHeight(t) * FOCAL_LENGTH / tz)
                    ELSE
                    CALL DrawCuboid(tx, ty, trafficWidth(t) * FOCAL_LENGTH / tz, trafficHeight(t) * FOCAL_LENGTH / tz, trafficWidth(t) * .3 * FOCAL_LENGTH / tz, trafficColor, _RGB32(65, 65, 65), trafficColor)
                    END IF
                END IF
            END IF
        NEXT
        FOR pickupI = 1 TO PICKUP_COUNT
            pickupDepth = pickupZ(pickupI) - travelDistance
            IF pickupState(pickupI) = 0 AND pickupDepth >= zNear AND pickupDepth < zFar AND pickupDepth > 0 THEN
                pickupX = SCREEN_W / 2 + (RoadOffset#(pickupZ(pickupI) + CURVE_PHASE) + ROAD_HALF_WIDTH + SHOULDER_EXTRA + 260 - cameraWorldX - playerOffset) * FOCAL_LENGTH / pickupDepth
                pickupY = HORIZON_Y + (CAMERA_HEIGHT + cameraRoadHeight - RoadHeight#(pickupZ(pickupI))) * FOCAL_LENGTH / pickupDepth
                CALL DrawSprite(pickupImages(pickupAnim), pickupX, pickupY, 593.75 * FOCAL_LENGTH / pickupDepth, 950 * FOCAL_LENGTH / pickupDepth)
            END IF
        NEXT
    NEXT i

    ' -------------------------
    ' Player car sprite and synchronized collision rectangle.
    ' Sprite and collision rectangle share the same dimensions.
    IF blastStarted = 0 THEN
    CALL DrawSprite(spriteImages(carAnimSlot), SCREEN_W / 2, CAR_COLLISION_BOX_BOTTOM_Y, carCollisionHalfWidthPx * 2, carCollisionHeightPx)

    IF exhaustTime > 0 THEN
        exhaustX = SCREEN_W / 2 + carCollisionHalfWidthPx * .72
        exhaustY = CAR_COLLISION_BOX_BOTTOM_Y - 9
        flameScale = exhaustTime / .15
        LINE (exhaustX - 4, exhaustY)-(exhaustX + 4, exhaustY + 9 * flameScale), _RGBA32(255, 90, 15, 220), BF
        LINE (exhaustX - 2, exhaustY)-(exhaustX + 2, exhaustY + 5 * flameScale), _RGB32(255, 235, 110), BF
        CIRCLE (exhaustX + 5, exhaustY + 12 * flameScale), 2, _RGBA32(255, 145, 30, 180)
    END IF
    ' Debug collision box remains visible during sprite-engine integration.
    ' Debug collision box hidden; collision physics unchanged.

    ELSE
        CALL DrawSprite(wreckImage, SCREEN_W / 2, CAR_COLLISION_BOX_BOTTOM_Y, _WIDTH(wreckImage) * 2, _HEIGHT(wreckImage) * 2)
    END IF
    ' Filled translucent discs using horizontal scanlines; no image allocations.
    FOR fxI = 1 TO SMOKE_COUNT
        IF smokeLife(fxI) > 0 THEN
            fxFade = smokeLife(fxI) / smokeMax(fxI)
            fxRadius = INT(smokeSize(fxI) * (1.7 - .7 * fxFade))
            fxAlpha = INT(195 * fxFade)
            fxColor = _RGBA32(smokeShade(fxI), smokeShade(fxI), smokeShade(fxI), fxAlpha)
            FOR fxRow = -fxRadius TO fxRadius
                fxSpan = INT(SQR(fxRadius * fxRadius - fxRow * fxRow))
                LINE (smokeX(fxI) - fxSpan, smokeY(fxI) + fxRow)-(smokeX(fxI) + fxSpan, smokeY(fxI) + fxRow), fxColor
            NEXT
        END IF
    NEXT
    FOR fxI = 1 TO FX_COUNT
        IF blastLife(fxI) > 0 THEN
            fxFade = blastLife(fxI) / blastMax(fxI)
            fxRadius = INT(blastSize(fxI) * (1.5 - .5 * fxFade))
            fxAlpha = INT(230 * fxFade)
            IF fxFade > .35 THEN
                fxColor = _RGBA32(255, INT(65 + 185 * fxFade), INT(25 + 100 * fxFade), fxAlpha)
            ELSE
                fxColor = _RGBA32(15, 13, 12, fxAlpha)
            END IF
            FOR fxRow = -fxRadius TO fxRadius
                fxSpan = INT(SQR(fxRadius * fxRadius - fxRow * fxRow))
                LINE (blastX(fxI) - fxSpan, blastY(fxI) + fxRow)-(blastX(fxI) + fxSpan, blastY(fxI) + fxRow), fxColor
            NEXT
        END IF
    NEXT

    ' -------------------------
     ' FPS counter
    ' -------------------------
    frameCount = frameCount + 1
    IF TIMER - fpsClock >= 1 THEN
        fpsValue = frameCount
        frameCount = 0
        fpsClock = TIMER
    END IF

    ' -------------------------
    ' Minimal bottom status bar
    ' -------------------------
    LINE (0, SCREEN_H - 27)-(SCREEN_W - 1, SCREEN_H - 1), _RGB32(55, 55, 55), BF

    _PRINTMODE _KEEPBACKGROUND
    COLOR _RGB32(205, 205, 205)
    musicShown = musicGameLevel
    IF inMenu THEN musicShown = musicMenuLevel
    IF musicMuted THEN musicShown = 0
    hudText = LTRIM$(STR$(INT(INT(travelDistance / WORLD_PER_KM * 10 + .5) / 10))) + "." + LTRIM$(STR$(INT(travelDistance / WORLD_PER_KM * 10 + .5) MOD 10)) + " / " + LTRIM$(STR$(finishKm)) + ".0 km"
    _PRINTSTRING (12, SCREEN_H - 19), "WSAD | H HUD | E Pickup | ESC Pause | M mute | [] Music " + LTRIM$(STR$(musicShown)) + "% | SFX " + LTRIM$(STR$(sfxLevel)) + "%" + " | Dist: " + hudText

    _PRINTSTRING (SCREEN_W - 82, SCREEN_H - 19), "FPS: " + LTRIM$(STR$(fpsValue))

    IF NOT inMenu THEN
        raceClockText = "TIME: " + RaceTimeText$(raceTime)
        IF raceClockText <> raceClockCached THEN
            _DEST raceClockImage
            CLS , _RGBA32(0, 0, 0, 0)
            _FONT 16
            _PRINTMODE _KEEPBACKGROUND
            COLOR menuInk
            _PRINTSTRING (0, 0), raceClockText
            _DEST scr
            raceClockCached = raceClockText
        END IF
        _PUTIMAGE ((SCREEN_W - LEN(raceClockText) * 16) / 2, 15)-((SCREEN_W + LEN(raceClockText) * 16) / 2 - 1, 46), raceClockImage, , (0, 0)-(LEN(raceClockText) * 8 - 1, 15)
    END IF

    CALL DrawHudGauge(hudFace(0), 15&, CLNG(SCREEN_H - 157), 0, (speedValue / MAX_SPEED * 100), hudInk)
    CALL DrawRpmNeedle(15&, CLNG(SCREEN_H - 157), engineRPM, hudInk)
    CALL DrawHudGauge(hudFace(1), CLNG(SCREEN_W - 219), CLNG(SCREEN_H - 157), 1, (CDBL(carHP)), hudInk)
    CALL DrawHudGauge(hudFace(2), CLNG(SCREEN_W - 115), CLNG(SCREEN_H - 157), 2, (fuel), hudInk)
    hudProgress = travelDistance / (WORLD_PER_KM * finishKm)
    IF hudProgress > 1 THEN hudProgress = 1
    LINE (0, SCREEN_H - 42)-(SCREEN_W - 1, SCREEN_H - 28), _RGBA32(0, 0, 0, 128), BF
    IF hudProgress * SCREEN_W >= 1 THEN LINE (0, SCREEN_H - 42)-(INT(hudProgress * SCREEN_W) - 1, SCREEN_H - 28), _RGB32(255, 255, 255), BF
    FOR pickupI = 1 TO PICKUP_COUNT
        IF pickupState(pickupI) <> 1 THEN
            pickupMarker = INT(pickupZ(pickupI) / (finishKm * WORLD_PER_KM) * SCREEN_W)
            pickupInk = hudInk
            IF pickupState(pickupI) = 2 THEN pickupInk = _RGB32(120, 120, 120)
            IF pickupState(pickupI) = 0 THEN LINE (pickupMarker - 3, SCREEN_H - 42)-(pickupMarker + 3, SCREEN_H - 28), pickupInk, BF
            FOR k = 0 TO 5
                LINE (pickupMarker - 5 + k, SCREEN_H - 50 + k)-(pickupMarker + 5 - k, SCREEN_H - 50 + k), pickupInk
            NEXT
        END IF
    NEXT
    COLOR hudInk
    _PRINTSTRING (SCREEN_W - 270, SCREEN_H - 19), "Chick points: " + LTRIM$(STR$(chickPoints)) + "/5"
    IF pickupNearby > 0 THEN
        pickupMessage = "Slow down and press E to pickup girl"
        IF pickupReady > 0 THEN pickupMessage = "Press E to pickup girl"
        LINE (SCREEN_W / 2 - LEN(pickupMessage) * 4 - 8, SCREEN_H / 2 - 12)-(SCREEN_W / 2 + LEN(pickupMessage) * 4 + 8, SCREEN_H / 2 + 12), _RGBA32(0, 0, 0, 191), BF
        LINE (SCREEN_W / 2 - LEN(pickupMessage) * 4 - 8, SCREEN_H / 2 - 12)-(SCREEN_W / 2 + LEN(pickupMessage) * 4 + 8, SCREEN_H / 2 + 12), hudInk, B
        _PRINTSTRING ((SCREEN_W - LEN(pickupMessage) * 8) / 2, SCREEN_H / 2 - 8), pickupMessage
    END IF
    IF explosionTime > 0 THEN
        explosionTime = explosionTime - frameStep
        IF explosionTime < 0 THEN explosionTime = 0
    END IF
    keyCode = _KEYHIT
    IF keyCode = ASC("m") OR keyCode = ASC("M") THEN
        musicMuted = NOT musicMuted
        audioLastMode = -1
    END IF
    IF keyCode = ASC("[") THEN
        IF inMenu THEN
            musicMenuLevel = musicMenuLevel - 5
            IF musicMenuLevel < 0 THEN musicMenuLevel = 0
        ELSE
            musicGameLevel = musicGameLevel - 5
            IF musicGameLevel < 0 THEN musicGameLevel = 0
            sfxLevel = sfxLevel - 5
            IF sfxLevel < 0 THEN sfxLevel = 0
        END IF
        audioLastMode = -1
    END IF
    IF keyCode = ASC("]") THEN
        IF inMenu THEN
            musicMenuLevel = musicMenuLevel + 5
            IF musicMenuLevel > 90 THEN musicMenuLevel = 90
        ELSE
            musicGameLevel = musicGameLevel + 5
            IF musicGameLevel > 90 THEN musicGameLevel = 90
            sfxLevel = sfxLevel + 5
            IF sfxLevel > 90 THEN sfxLevel = 90
        END IF
        audioLastMode = -1
    END IF
    IF keyCode = 27 AND gameOver = 0 AND inMenu = 0 THEN pausedGame = NOT pausedGame
    IF inMenu AND keyCode = 27 THEN
        IF menuHelp THEN menuHelp = 0 ELSE quitGame = -1
    END IF
    WHILE _MOUSEINPUT: WEND
    mx = _MOUSEX: my = _MOUSEY: mouseNow = _MOUSEBUTTON(1)
    IF victoryPending THEN
        victoryPending = 0
        chickBackdrop = _COPYIMAGE(scr, 32)
        CALL PlayWgtFx(7)
        chickStart = TIMER
        DO
            chickElapsed = TIMER - chickStart
            IF chickElapsed < 0 THEN chickElapsed = chickElapsed + 86400
            chickFrame = INT(chickElapsed / .25)
            IF chickFrame > 15 THEN chickFrame = 15
            _PUTIMAGE (0, 0), chickBackdrop
            LINE (316, 237)-(963, 482), _RGBA32(0, 0, 0, 191), BF
            LINE (316, 237)-(963, 482), hudInk, B
            _PUTIMAGE (330, 251)-(949, 452), victoryFrames(chickFrame)
            _PRINTMODE _KEEPBACKGROUND
            COLOR hudInk
            _PRINTSTRING (580, 460), "PERFECT RUN!"
            _DISPLAY
            _LIMIT 60
        LOOP UNTIL chickElapsed >= 4
        _PUTIMAGE (0, 0), chickBackdrop
        _FREEIMAGE chickBackdrop
        DO WHILE _KEYHIT <> 0
        LOOP
        gameClock = TIMER(.001): carAnimClock = gameClock: fpsClock = gameClock: frameCount = 0
        WHILE _MOUSEINPUT: WEND
        mouseNow = _MOUSEBUTTON(1): mouseHeld = mouseNow
    END IF
    dialogChoice = 0
    IF inMenu THEN
        IF menuHelp THEN
            LINE (183, 216)-(1112, 518), _RGBA32(12, 35, 73, 191), BF
            LINE (175, 208)-(1104, 510), menuFill, BF
            LINE (175, 208)-(1104, 510), menuInk, B
        ELSE
            LINE (183, 216)-(1112, 518), _RGBA32(0, 0, 0, 191), BF
            LINE (175, 208)-(1104, 510), menuFill, BF
            _PUTIMAGE (175, 208)-(1104, 510), chickFrames(0), , (0, 0)-(_WIDTH(chickFrames(0)) - 1, _HEIGHT(chickFrames(0)) - 1)
            LINE (175, 208)-(1104, 510), menuInk, B
        END IF
        _PRINTMODE _KEEPBACKGROUND
        COLOR menuInk
        IF menuHelp THEN
            _PRINTSTRING ((SCREEN_W - LEN("WINTER GT 1985 RACER") * 8) / 2, 222), "WINTER GT 1985 RACER"
        ELSE
            _PUTIMAGE ((SCREEN_W - _WIDTH(menuTitleShadow) * 3) / 2 + 2, 214)-((SCREEN_W + _WIDTH(menuTitleShadow) * 3) / 2 - 1 + 2, 261), menuTitleShadow, , (0, 0)-(_WIDTH(menuTitleShadow) - 1, 15)
            _PUTIMAGE ((SCREEN_W - _WIDTH(menuTitleImage) * 3) / 2 + 0, 212)-((SCREEN_W + _WIDTH(menuTitleImage) * 3) / 2 - 1 + 0, 259), menuTitleImage, , (0, 0)-(_WIDTH(menuTitleImage) - 1, 15)
            LINE ((SCREEN_W - _WIDTH(menuSubtitleImage)) / 2 - 58, 483)-((SCREEN_W + _WIDTH(menuSubtitleImage)) / 2 + 57, 506), _RGBA32(0, 0, 0, 191), BF
            _PUTIMAGE ((SCREEN_W - _WIDTH(menuSubtitleImage)) / 2 + 0, 487)-((SCREEN_W + _WIDTH(menuSubtitleImage)) / 2 - 1 + 0, 502), menuSubtitleImage, , (0, 0)-(_WIDTH(menuSubtitleImage) - 1, 15)
        END IF
        IF menuHelp THEN
            _PRINTSTRING (195, 252), "CONTROLS / OBJECTIVE"
            _PRINTSTRING (195, 276), "W / S - Accelerate / Brake"
            _PRINTSTRING (195, 298), "A / D - Steer | H - HUD colour"
            _PRINTSTRING (195, 320), "M - Music mute | ESC - Pause"
            _PRINTSTRING (195, 342), "[ / ] - Music / SFX volume - / +"
            _PRINTSTRING (195, 376), "Reach 5 or 20 km. Avoid traffic"
            _PRINTSTRING (195, 398), "and watch fuel and HP."
            LINE (605, 252)-(605, 437), menuInk
            _PRINTSTRING (625, 252), "CHICK PICKUP SYSTEM (CPS)"
            _PRINTSTRING (625, 276), "Five girls wait on the right side of the road."
            _PRINTSTRING (625, 298), "Watch the distance bar and the warning 200 m ahead."
            _PRINTSTRING (625, 320), "Enter the highlighted right-lane zone (+/-25 m)."
            _PRINTSTRING (625, 342), "Slow to 5 km/h or less and press E to pick up."
            _PRINTSTRING (625, 364), "Each pickup earns 1 Chick Point. No reversing!"
            _PRINTSTRING (625, 386), "Collect up to 5 points and reach the finish."
            LINE (550, 466)-(730, 496), menuInk, BF
            IF mx >= 550 AND mx <= 730 AND my >= 466 AND my <= 496 THEN
                LINE (550, 466)-(730, 496), menuHover, BF
                IF mouseNow AND NOT mouseHeld THEN menuHelp = 0
            END IF
            LINE (550, 466)-(730, 496), menuLight, B
            COLOR menuLight
            _PRINTSTRING (624, 473), "Back"
        ELSE
            FOR rankGroup = 1 TO 2
                rankX = 175 + (rankGroup - 1) * 500
                _PUTIMAGE (rankX, 15)-(rankX + _WIDTH(topHeader(rankGroup)) * 2 - 1, 46), topHeader(rankGroup)
                COLOR menuInk
                FOR rankRow = 1 TO 3
                    rankLine = "---"
                    IF topStamp(rankGroup, rankRow) <> "" THEN
                        rankLine = LTRIM$(STR$(rankRow)) + " " + LEFT$(topUser(rankGroup, rankRow) + SPACE$(16), 16) + " " + RaceTimeText$(topTime(rankGroup, rankRow)) + " (" + topStamp(rankGroup, rankRow) + ")"
                    END IF
                    _PRINTSTRING (rankX, 53 + (rankRow - 1) * 20), rankLine
                NEXT
            NEXT
            FOR menuI = 0 TO 3
                menuX = 185 + menuI * 229
                SELECT CASE menuI
                    CASE 0: menuLabel = "Short run 5km"
                    CASE 1: menuLabel = "Long run 20km"
                    CASE 2: menuLabel = "Help"
                    CASE 3: menuLabel = "Exit"
                END SELECT
                IF mx >= menuX AND mx <= menuX + 222 AND my >= 446 AND my <= 476 THEN
                    LINE (menuX, 446)-(menuX + 222, 476), _RGBA32(12, 35, 73, 217), BF
                    LINE (menuX, 446)-(menuX + 222, 476), menuLight, B
                    COLOR menuLight
                    IF mouseNow AND NOT mouseHeld THEN
                        SELECT CASE menuI
                            CASE 0: finishKm = 5: mouseHeld = mouseNow: GOTO RestartRace
                            CASE 1: finishKm = 20: mouseHeld = mouseNow: GOTO RestartRace
                            CASE 2: menuHelp = -1
                            CASE 3: quitGame = -1
                        END SELECT
                    END IF
                ELSE
                    LINE (menuX, 446)-(menuX + 222, 476), _RGBA32(215, 238, 253, 217), BF
                    LINE (menuX, 446)-(menuX + 222, 476), menuInk, B
                    COLOR menuInk
                END IF
                _PRINTSTRING (menuX + 111 - LEN(menuLabel) * 4, 453), menuLabel
            NEXT
        END IF
    ELSEIF pausedGame OR (gameOver <> 0 AND explosionTime <= 0) THEN
        dialogStats = "Distance: " + LTRIM$(STR$(INT(INT(travelDistance / WORLD_PER_KM * 10 + .5) / 10))) + "." + LTRIM$(STR$(INT(travelDistance / WORLD_PER_KM * 10 + .5) MOD 10)) + " km | Chick points: " + LTRIM$(STR$(chickPoints))
        dialogStats = dialogStats + " | Time: " + RaceTimeText$(raceTime)
        IF inMenu THEN
            dialogTitle = "WINTER GT 1985 RACER": leftText = "New game": rightText = "Exit"
            dialogStats = "TEN MEGA PRODUCTIONS"
        ELSEIF pausedGame THEN
            dialogTitle = "Go back to game?": leftText = "Yes": rightText = "No"
        ELSE
            dialogTitle = "GAME OVER - you crashed!"
            IF reason = "Out of fuel" THEN dialogTitle = "Out of fuel"
            IF gameOver = 1 THEN
                dialogTitle = "FINISH - congratulations!"
                IF newRecord THEN dialogTitle = "FINISH - NEW TRACK RECORD!"
            END IF
            leftText = "Try again": rightText = "Back to menu"
            IF reason = "Out of fuel" THEN leftText = "Play again"
        END IF
        dialogTop = 280: dialogBottom = 420: dialogButtonY = 370
        IF gameOver <> 0 AND NOT pausedGame THEN
            dialogTop = 170: dialogBottom = 530: dialogButtonY = 480
        END IF
        LINE (320, dialogTop)-(960, dialogBottom), _RGBA32(0, 0, 0, 191), BF
        LINE (320, dialogTop)-(960, dialogBottom), hudInk, B
        _PRINTMODE _KEEPBACKGROUND
        COLOR hudInk
        _PRINTSTRING ((SCREEN_W - LEN(dialogTitle) * 8) / 2, dialogTop + 15), dialogTitle
        _PRINTSTRING ((SCREEN_W - LEN(dialogStats) * 8) / 2, dialogTop + 50), dialogStats
        IF gameOver <> 0 AND NOT pausedGame THEN
            ' Fixed axes: 0..route length and 0..200 km/h.
            graphGrid = _RGBA32(_RED32(hudInk), _GREEN32(hudInk), _BLUE32(hudInk), 51)
            _PRINTSTRING (350, 245), "v [km/h]"
            FOR graphTick = 0 TO 200 STEP 50
                graphY = 432 - graphTick * 160 / 200
                LINE (390, graphY)-(925, graphY), graphGrid
                graphLabel = LTRIM$(STR$(graphTick))
                _PRINTSTRING (382 - LEN(graphLabel) * 8, graphY - 8), graphLabel
            NEXT
            graphStep = 1
            IF finishKm = 20 THEN graphStep = 5
            FOR graphTick = 0 TO finishKm STEP graphStep
                graphX = 390 + graphTick * 535 / finishKm
                LINE (graphX, 272)-(graphX, 432), graphGrid
                graphLabel = LTRIM$(STR$(graphTick))
                _PRINTSTRING (graphX - LEN(graphLabel) * 4, 437), graphLabel
            NEXT
            LINE (390, 272)-(390, 432), hudInk
            LINE (390, 432)-(925, 432), hudInk
            _PRINTSTRING (877, 455), "s [km]"
            graphPrevX = 390: graphPrevY = 432
            FOR telemetryIdx = 1 TO telemetryNext - 1
                graphX = 390 + telemetryIdx * 53.5 / finishKm
                graphY = 432 - raceSpeedLog(telemetryIdx) * .8
                LINE (graphPrevX, graphPrevY)-(graphX, graphY), hudInk
                graphPrevX = graphX: graphPrevY = graphY
            NEXT
            ' Partial last interval on failed runs; do not extend beyond actual distance.
            IF telemetryEndKm > (telemetryNext - 1) / 10# THEN
                graphX = 390 + telemetryEndKm * 535 / finishKm
                graphY = 432 - telemetryEndSpeed * .8
                LINE (graphPrevX, graphPrevY)-(graphX, graphY), hudInk
            END IF
        END IF
        IF mx >= 350 AND mx <= 620 AND my >= dialogButtonY AND my <= dialogButtonY + 30 THEN
            LINE (350, dialogButtonY)-(620, dialogButtonY + 30), _RGBA32(_RED32(hudInk), _GREEN32(hudInk), _BLUE32(hudInk), 64), BF
            IF mouseNow AND NOT mouseHeld THEN dialogChoice = 1
        END IF
        IF mx >= 660 AND mx <= 930 AND my >= dialogButtonY AND my <= dialogButtonY + 30 THEN
            LINE (660, dialogButtonY)-(930, dialogButtonY + 30), _RGBA32(_RED32(hudInk), _GREEN32(hudInk), _BLUE32(hudInk), 64), BF
            IF mouseNow AND NOT mouseHeld THEN dialogChoice = 2
        END IF
        LINE (350, dialogButtonY)-(620, dialogButtonY + 30), hudInk, B
        LINE (660, dialogButtonY)-(930, dialogButtonY + 30), hudInk, B
        _PRINTSTRING (485 - LEN(leftText) * 4, dialogButtonY + 7), leftText
        _PRINTSTRING (795 - LEN(rightText) * 4, dialogButtonY + 7), rightText
        IF dialogChoice = 1 THEN
            IF inMenu OR gameOver THEN
                mouseHeld = mouseNow
                GOTO RestartRace
            END IF
            pausedGame = 0: gameClock = TIMER(.001): carAnimClock = gameClock
        ELSEIF dialogChoice = 2 THEN
            IF inMenu THEN
                quitGame = -1
            ELSE
                inMenu = -1: pausedGame = 0
            END IF
        END IF
    END IF
    audioMode = 0
    IF inMenu THEN audioMode = 1
    IF musicMuted THEN audioMode = 2
    IF audioMode <> audioLastMode THEN
        IF audioH(0) > 0 THEN
            SELECT CASE audioMode
                CASE 0: _SNDVOL audioH(0), musicGameLevel / 100
                CASE 1: _SNDVOL audioH(0), musicMenuLevel / 100
                CASE 2: _SNDVOL audioH(0), 0
            END SELECT
        END IF
        audioLastMode = audioMode
    END IF
    ' Continuous phase resampling of the original engine WAV (mono PCM16).
    IF inMenu = 0 AND pausedGame = 0 AND gameOver = 0 AND engineCount > 1 AND engineOutRate > 0 THEN
        engineRate = (0.65 + 1.65 * engineRPM / 5000) * 22050 / engineOutRate
        engineGain = (sfxLevel / 100) * (.45 + .55 * engineRPM / 5000)
        DO WHILE _SNDRAWLEN < .035
            engineIndex = INT(enginePhase)
            engineSample = CVI(MID$(engineBytes, 45 + engineIndex * 2, 2)) / 32768#
            _SNDRAW engineSample * engineGain
            enginePhase = enginePhase + engineRate
            IF enginePhase >= engineCount THEN enginePhase = enginePhase - engineCount
        LOOP
    END IF
    mouseHeld = mouseNow
    _DISPLAY
    chickDown = (_KEYDOWN(ASC("e")) OR _KEYDOWN(ASC("E")))
    IF chickDown AND NOT chickHeld AND gameOver = 0 AND NOT quitGame AND NOT pausedGame AND NOT inMenu AND pickupReady > 0 THEN
        pickupState(pickupReady) = 1
        chickPoints = chickPoints + 1
        CALL PlayWgtFx(6)
        speedValue = 0: lateralVelocity = 0
        chickBackdrop = _COPYIMAGE(scr, 32)
        chickStart = TIMER
        DO
            chickElapsed = TIMER - chickStart
            IF chickElapsed < 0 THEN chickElapsed = chickElapsed + 86400
            chickFrame = INT(chickElapsed / .15)
            IF chickFrame > 15 THEN chickFrame = 15
            _PUTIMAGE (0, 0), chickBackdrop
            LINE (316, 237)-(963, 482), _RGBA32(0, 0, 0, 191), BF
            LINE (316, 237)-(963, 482), hudInk, B
            _PUTIMAGE (330, 251)-(949, 452), chickFrames(chickFrame)
            _PRINTMODE _KEEPBACKGROUND
            COLOR hudInk
            _PRINTSTRING (584, 460), "CHICK POINT +1"
            _DISPLAY
            _LIMIT 60
        LOOP UNTIL chickElapsed >= 2.8
        _FREEIMAGE chickBackdrop
        DO WHILE _KEYHIT <> 0
        LOOP
        gameClock = TIMER(.001)
        carAnimClock = gameClock
        fpsClock = gameClock
        frameCount = 0
    END IF
    chickHeld = chickDown

LOOP UNTIL quitGame

FOR audioI = 0 TO 8
    IF audioH(audioI) > 0 THEN
        _SNDSTOP audioH(audioI)
        _SNDCLOSE audioH(audioI)
    END IF
NEXT
SCREEN 0
FOR k = 0 TO 2
    _FREEIMAGE pickupImages(k)
NEXT
FOR k = 0 TO 15
    _FREEIMAGE chickFrames(k)
    _FREEIMAGE victoryFrames(k)
NEXT k
FOR k = 0 TO 2
    IF hudFace(k) < -1 THEN _FREEIMAGE hudFace(k)
NEXT k
IF wreckImage < -1 THEN _FREEIMAGE wreckImage
FOR npcFree = 0 TO 4
    _FREEIMAGE deerImages(npcFree)
NEXT npcFree
_FREEIMAGE dungImage
FOR npcFree = 0 TO 7
    _FREEIMAGE npcImages(npcFree)
NEXT npcFree
FOR crateFreeKind = 4 TO 5
    FOR crateFreeFrame = 0 TO 3
        _FREEIMAGE crateImages(crateFreeKind, crateFreeFrame)
    NEXT crateFreeFrame
NEXT crateFreeKind
_FREEIMAGE mountainImage
_FREEIMAGE raceClockImage
_FREEIMAGE menuTitleImage
_FREEIMAGE menuTitleShadow
_FREEIMAGE menuSubtitleImage
_FREEIMAGE menuSubtitleShadow
_FREEIMAGE scr
SYSTEM

' ============================================================
' Horizontal road-centre function.
'
' worldDistance - distance along the road from the world origin.
' Consecutive curves alternate direction.
' ============================================================
FUNCTION RoadOffset# (worldDistance AS DOUBLE)
    DIM cycleNo AS LONG
    DIM u AS DOUBLE
    DIM easing AS DOUBLE
    DIM startOffset AS DOUBLE
    DIM direction AS DOUBLE

    cycleNo = INT(worldDistance / CURVE_LENGTH)
    u = (worldDistance - cycleNo * CURVE_LENGTH) / CURVE_LENGTH

    ' Alternate the direction of consecutive curves.
    IF (cycleNo MOD 2) = 0 THEN
        startOffset = 0
        direction = 1
    ELSE
        startOffset = CURVE_AMPLITUDE
        direction = -1
    END IF

    ' Smooth half-cosine curve profile.
    easing = (1 - COS(PI# * u)) / 2

    RoadOffset# = startOffset + direction * CURVE_AMPLITUDE * easing
END FUNCTION

' ============================================================
' Signed curvature of the road centreline.
'
' The road is represented as lateral position x(s), where s
' is distance along the road. Derivatives are estimated with
' a central finite difference.
'
' kappa = x'' / (1 + x'^2)^(3/2)
'
' Positive curvature corresponds to a right-hand bend.
' ============================================================
FUNCTION RoadCurvature# (worldDistance AS DOUBLE)
    DIM sampleStep AS DOUBLE
    DIM xMinus AS DOUBLE
    DIM xCenter AS DOUBLE
    DIM xPlus AS DOUBLE
    DIM firstDerivative AS DOUBLE
    DIM secondDerivative AS DOUBLE

    sampleStep = 25

    xMinus = RoadOffset#(worldDistance - sampleStep)
    xCenter = RoadOffset#(worldDistance)
    xPlus = RoadOffset#(worldDistance + sampleStep)

    firstDerivative = (xPlus - xMinus) / (2 * sampleStep)
    secondDerivative = (xPlus - 2 * xCenter + xMinus) / (sampleStep * sampleStep)

    RoadCurvature# = secondDerivative / ((1 + firstDerivative * firstDerivative) ^ 1.5)
END FUNCTION

' ============================================================
' Vertical road elevation.
' Positive values represent higher road sections.
' ============================================================
FUNCTION RoadHeight# (worldDistance AS DOUBLE)
    RoadHeight# = HILL_AMPLITUDE * SIN(2 * PI# * worldDistance / HILL_WAVELENGTH)
END FUNCTION

' ============================================================
' Draw roadside objects.
' Tree IDs 1..5 use the original NPM sprites.
' Marker ID 6 uses the original procedural cuboid design.
' ============================================================
SUB DrawRoadsideObject (spriteID AS INTEGER, centerX AS DOUBLE, baseY AS DOUBLE, widthPx AS DOUBLE, heightPx AS DOUBLE, depthPx AS DOUBLE)
    IF widthPx < 1 OR heightPx < 1 THEN EXIT SUB
    IF centerX < -widthPx * 3 OR centerX > SCREEN_W + widthPx * 3 THEN EXIT SUB
    IF baseY < -heightPx * 2 OR baseY > SCREEN_H + heightPx * 2 THEN EXIT SUB

    IF spriteID >= 1 AND spriteID <= 5 THEN
        CALL DrawSprite(spriteImages(spriteID), centerX, baseY, widthPx, heightPx)
    ELSEIF spriteID = 6 THEN
        ' Procedural pale post with red reflector band, as in the original
        ' geometric roadside renderer (kept independent from sprite art).
        CALL DrawCuboid(centerX, baseY, widthPx, heightPx, depthPx, markerFront, markerSide, markerTop)
        LINE (centerX - widthPx * .5, baseY - heightPx * .72)-(centerX + widthPx * .5, baseY - heightPx * .52), markerStripe, BF
    END IF
END SUB

' ============================================================
' Draw a cuboid from three visible faces in screen space.
' Dimensions are already perspective-scaled by the caller.
' ============================================================
SUB DrawCuboid (centerX AS DOUBLE, baseY AS DOUBLE, widthPx AS DOUBLE, heightPx AS DOUBLE, depthPx AS DOUBLE, frontColor AS LONG, sideColor AS LONG, topColor AS LONG)
    DIM leftX AS DOUBLE
    DIM rightX AS DOUBLE
    DIM topY AS DOUBLE
    DIM depthX AS DOUBLE
    DIM depthY AS DOUBLE

    IF widthPx < 1 OR heightPx < 1 THEN EXIT SUB

    leftX = centerX - widthPx * .5
    rightX = centerX + widthPx * .5
    topY = baseY - heightPx

    depthX = depthPx * .45
    depthY = depthPx * .28

    ' Top face.
    CALL FillQuad(leftX, topY, rightX, topY, rightX + depthX, topY - depthY, leftX + depthX, topY - depthY, topColor)

    ' Right side face.
    CALL FillQuad(rightX, topY, rightX + depthX, topY - depthY, rightX + depthX, baseY - depthY, rightX, baseY, sideColor)

    ' Front face.
    CALL FillQuad(leftX, topY, rightX, topY, rightX, baseY, leftX, baseY, frontColor)
END SUB

' ============================================================
' Draw a sprite with perspective-scaled destination dimensions.
' Palette index 0 in the source image is fully transparent.
' ============================================================
SUB DrawSprite (spriteHandle AS LONG, centerX AS DOUBLE, baseY AS DOUBLE, widthPx AS DOUBLE, heightPx AS DOUBLE)
    DIM leftX AS LONG
    DIM rightX AS LONG
    DIM topY AS LONG
    DIM bottomY AS LONG

    IF spriteHandle = 0 THEN EXIT SUB
    IF widthPx < 1 OR heightPx < 1 THEN EXIT SUB

    ' Cull only sprites that are completely outside the viewport.
    ' Keep the original projected rectangle: _PUTIMAGE clips it naturally.
    ' Clamping the rectangle would rescale a partly off-screen sprite and
    ' could make nearby trees look like short trunks or stumps.
    IF centerX + widthPx * .5 < 0 THEN EXIT SUB
    IF centerX - widthPx * .5 >= SCREEN_W THEN EXIT SUB
    IF baseY < 0 THEN EXIT SUB
    IF baseY - heightPx >= SCREEN_H THEN EXIT SUB

    ' CLNG is required here: CINT is only 16-bit and overflows
    ' when nearby roadside sprites become very large in perspective.
    leftX = CLNG(centerX - widthPx * .5)
    rightX = CLNG(centerX + widthPx * .5)
    topY = CLNG(baseY - heightPx)
    bottomY = CLNG(baseY)

    IF rightX < leftX OR bottomY < topY THEN EXIT SUB

    _PUTIMAGE (leftX, topY)-(rightX, bottomY), spriteHandle
END SUB

' ============================================================
' Load the embedded 64-colour mountain panorama from BI DATA.
' The panorama is opaque and stored as indexed RLE:
' width, height, run count, 64 RGB triples, then (runLength,index).
' ============================================================
SUB LoadMountainBackground
    DIM imageW AS LONG
    DIM imageH AS LONG
    DIM runCount AS LONG
    DIM runIndex AS LONG
    DIM runLength AS LONG
    DIM shade AS INTEGER
    DIM paletteIndex AS INTEGER
    DIM paletteR(1 TO 64) AS INTEGER
    DIM paletteG(1 TO 64) AS INTEGER
    DIM paletteB(1 TO 64) AS INTEGER
    DIM px AS LONG
    DIM py AS LONG
    DIM pixelIndex AS LONG
    DIM pixelColor AS _UNSIGNED LONG

    READ imageW, imageH, runCount

    FOR paletteIndex = 1 TO 64
        READ paletteR(paletteIndex), paletteG(paletteIndex), paletteB(paletteIndex)
    NEXT paletteIndex

    mountainImage = _NEWIMAGE(imageW, imageH, 32)
    _DEST mountainImage
    CLS , _RGB32(0, 0, 0)

    px = 0
    py = 0

    FOR runIndex = 1 TO runCount
        READ runLength, shade
        pixelColor = _RGB32(paletteR(shade), paletteG(shade), paletteB(shade))
        FOR pixelIndex = 1 TO runLength
            PSET (px, py), pixelColor
            px = px + 1
            IF px >= imageW THEN
                px = 0
                py = py + 1
            END IF
        NEXT pixelIndex
    NEXT runIndex

    _DEST 0
END SUB

' ============================================================
' Load per-image 64-colour indexed RLE assets from the included
' DATA block. Index 0 is transparent; indices 1..15 are RGB.
'
' Data per image:
' width, height, run count
' 64 RGB palette triples
' run-length / palette-index pairs
' ============================================================
SUB LoadRacingSpriteAssets (images() AS LONG)
    DIM imageCount AS LONG
    DIM imageIndex AS LONG
    DIM imageSlot AS LONG
    DIM imageW AS LONG
    DIM imageH AS LONG
    DIM runCount AS LONG
    DIM runIndex AS LONG
    DIM runLength AS LONG
    DIM shade AS INTEGER
    DIM paletteIndex AS INTEGER
    DIM paletteR(1 TO 64) AS INTEGER
    DIM paletteG(1 TO 64) AS INTEGER
    DIM paletteB(1 TO 64) AS INTEGER
    DIM px AS LONG
    DIM py AS LONG
    DIM pixelIndex AS LONG
    DIM pixelColor AS _UNSIGNED LONG

    READ imageCount

    FOR imageIndex = 0 TO imageCount - 1
        READ imageW, imageH, runCount
        imageSlot = LBOUND(images) + imageIndex

        FOR paletteIndex = 1 TO 64
            READ paletteR(paletteIndex), paletteG(paletteIndex), paletteB(paletteIndex)
        NEXT paletteIndex

        images(imageSlot) = _NEWIMAGE(imageW, imageH, 32)
        _DEST images(imageSlot)
        CLS , _RGBA32(0, 0, 0, 0)

        px = 0
        py = 0

        FOR runIndex = 1 TO runCount
            READ runLength, shade

            IF shade > 0 THEN
                pixelColor = _RGBA32(paletteR(shade), paletteG(shade), paletteB(shade), 255)
                FOR pixelIndex = 1 TO runLength
                    PSET (px, py), pixelColor
                    px = px + 1
                    IF px >= imageW THEN
                        px = 0
                        py = py + 1
                    END IF
                NEXT pixelIndex
            ELSE
                ' Transparent run: advance without drawing.
                FOR pixelIndex = 1 TO runLength
                    px = px + 1
                    IF px >= imageW THEN
                        px = 0
                        py = py + 1
                    END IF
                NEXT pixelIndex
            END IF
        NEXT runIndex
    NEXT imageIndex

    _DEST 0
END SUB

' ============================================================
' Fill a convex quadrilateral using horizontal scanlines.
' Vertices may have arbitrary screen-space Y coordinates.
' ============================================================
SUB FillQuad (x1 AS DOUBLE, y1 AS DOUBLE, x2 AS DOUBLE, y2 AS DOUBLE, x3 AS DOUBLE, y3 AS DOUBLE, x4 AS DOUBLE, y4 AS DOUBLE, fillColor AS LONG)
    DIM px(1 TO 4) AS DOUBLE
    DIM py(1 TO 4) AS DOUBLE
    DIM intersections(1 TO 4) AS DOUBLE
    DIM i AS LONG, j AS LONG, k AS LONG
    DIM yMin AS DOUBLE, yMax AS DOUBLE
    DIM yStart AS LONG, yEnd AS LONG, yy AS LONG
    DIM scanY AS DOUBLE
    DIM xHit AS DOUBLE
    DIM n AS LONG
    DIM temp AS DOUBLE

    px(1) = x1: py(1) = y1
    px(2) = x2: py(2) = y2
    px(3) = x3: py(3) = y3
    px(4) = x4: py(4) = y4

    yMin = py(1): yMax = py(1)
    FOR i = 2 TO 4
        IF py(i) < yMin THEN yMin = py(i)
        IF py(i) > yMax THEN yMax = py(i)
    NEXT i

    yStart = INT(yMin)
    yEnd = INT(yMax)

    IF yEnd < 0 OR yStart > SCREEN_H - 1 THEN EXIT SUB
    IF yStart < 0 THEN yStart = 0
    IF yEnd > SCREEN_H - 1 THEN yEnd = SCREEN_H - 1

    FOR yy = yStart TO yEnd
        scanY = yy + .5
        n = 0

        FOR i = 1 TO 4
            j = i + 1
            IF j > 4 THEN j = 1

            IF (scanY >= py(i) AND scanY < py(j)) OR (scanY >= py(j) AND scanY < py(i)) THEN
                IF py(j) <> py(i) THEN
                    xHit = px(i) + (scanY - py(i)) * (px(j) - px(i)) / (py(j) - py(i))
                    n = n + 1
                    intersections(n) = xHit
                END IF
            END IF
        NEXT i

        IF n >= 2 THEN
            ' Sort intersections; a convex quad normally has two.
            FOR i = 1 TO n - 1
                FOR j = i + 1 TO n
                    IF intersections(j) < intersections(i) THEN
                        temp = intersections(i)
                        intersections(i) = intersections(j)
                        intersections(j) = temp
                    END IF
                NEXT j
            NEXT i

            LINE (intersections(1), yy)-(intersections(n), yy), fillColor
        END IF
    NEXT yy
END SUB

' ============================================================
' Draw a trapezoid with horizontal top and bottom edges.
' Parameters: top-left/top-right points, then bottom-right/bottom-left.
' Scanline interpolation fills the trapezoid sides.
' ============================================================
SUB FillTrapezoid (xTopLeft AS DOUBLE, yTop AS DOUBLE, xTopRight AS DOUBLE, yTop2 AS DOUBLE, xBottomRight AS DOUBLE, yBottom AS DOUBLE, xBottomLeft AS DOUBLE, yBottom2 AS DOUBLE, fillColor AS LONG)
    DIM yStart AS LONG, yEnd AS LONG, yy AS LONG
    DIM t AS DOUBLE
    DIM xl AS DOUBLE, xr AS DOUBLE
    DIM xTopL AS DOUBLE, xTopR AS DOUBLE
    DIM xBotL AS DOUBLE, xBotR AS DOUBLE

    xTopL = xTopLeft
    xTopR = xTopRight
    xBotL = xBottomLeft
    xBotR = xBottomRight

    yStart = INT(yTop)
    yEnd = INT(yBottom)

    IF yEnd < yStart THEN EXIT SUB
    IF yEnd < 0 OR yStart > SCREEN_H - 1 THEN EXIT SUB

    IF yStart < 0 THEN yStart = 0
    IF yEnd > SCREEN_H - 1 THEN yEnd = SCREEN_H - 1

    IF yBottom = yTop THEN
        LINE (xTopL, yStart)-(xTopR, yStart), fillColor
        EXIT SUB
    END IF

    FOR yy = yStart TO yEnd
        t = (yy - yTop) / (yBottom - yTop)
        IF t < 0 THEN t = 0
        IF t > 1 THEN t = 1

        xl = xTopL + (xBotL - xTopL) * t
        xr = xTopR + (xBotR - xTopR) * t

        IF xl > xr THEN SWAP xl, xr
        LINE (xl, yy)-(xr, yy), fillColor
    NEXT yy
END SUB

SUB SpawnTraffic (idx AS INTEGER, spawnAt AS DOUBLE, kinds() AS INTEGER, positions() AS DOUBLE, offsets() AS DOUBLE, velocities() AS DOUBLE, widths() AS DOUBLE, heights() AS DOUBLE, hits() AS INTEGER)
    DIM roll AS DOUBLE
    roll = RND
    positions(idx) = spawnAt
    hits(idx) = 0
    deerAge(idx) = 0: dungHit(idx) = 0
    deerDir(idx) = -1
    npcModel(idx) = INT(RND * 4)
    offsets(idx) = 900
    velocities(idx) = 0
    widths(idx) = 580
    heights(idx) = 420
    SELECT CASE roll
        CASE IS < .35
            kinds(idx) = 1: velocities(idx) = 450
        CASE IS < .65
            kinds(idx) = 2: offsets(idx) = -900: velocities(idx) = -450
        CASE IS < .75
            kinds(idx) = 3: offsets(idx) = (RND - .5) * 2200: widths(idx) = 650: heights(idx) = 594: deerOrigin(idx) = offsets(idx)
        CASE IS < .85
            kinds(idx) = 4: widths(idx) = 300: heights(idx) = 300
        CASE IS < .95
            kinds(idx) = 5: widths(idx) = 300: heights(idx) = 300
        CASE ELSE
            kinds(idx) = 3: offsets(idx) = (RND - .5) * 2200: widths(idx) = 650: heights(idx) = 594: deerOrigin(idx) = offsets(idx)
    END SELECT
END SUB


' Procedural pickup sprites, generated once, no embedded asset data.
SUB BuildCrateImages
    DIM kind AS INTEGER, previousDest AS LONG
    DIM pulse AS INTEGER, edgeCol AS LONG
    DIM frontCol AS LONG, sideCol AS LONG, topCol AS LONG, trimCol AS LONG, symbolCol AS LONG
    previousDest = _DEST
    FOR kind = 4 TO 5
        FOR pulse = 0 TO 3
        crateImages(kind, pulse) = _NEWIMAGE(48, 48, 32)
        _DEST crateImages(kind, pulse)
        CLS , _RGBA32(0, 0, 0, 0)
        IF kind = 4 THEN
            frontCol = _RGB32(57, 136, 75): sideCol = _RGB32(40, 99, 59)
            topCol = _RGB32(119, 185, 120): trimCol = _RGB32(39, 110, 58)
            symbolCol = _RGB32(243, 245, 237)
        ELSE
            frontCol = _RGB32(217, 174, 56): sideCol = _RGB32(155, 115, 30)
            topCol = _RGB32(242, 216, 121): trimCol = _RGB32(182, 139, 39)
            symbolCol = _RGB32(57, 55, 44)
        END IF
        CALL FillQuad(0, 10, 10, 0, 47, 0, 37, 10, topCol)
        CALL FillQuad(37, 10, 47, 0, 47, 37, 37, 47, sideCol)
        LINE (0, 10)-(37, 47), frontCol, BF
        LINE (0, 10)-(37, 13), trimCol, BF
        LINE (0, 44)-(37, 47), trimCol, BF
        IF kind = 4 THEN
            LINE (15, 17)-(22, 40), symbolCol, BF
            LINE (7, 25)-(30, 32), symbolCol, BF
        ELSE
            LINE (7, 17)-(22, 39), symbolCol, BF
            LINE (10, 20)-(19, 26), _RGB32(232, 239, 242), BF
            LINE (5, 39)-(24, 41), symbolCol, BF
            LINE (23, 30)-(27, 30), symbolCol
            LINE (27, 30)-(27, 35), symbolCol
            LINE (27, 35)-(31, 35), symbolCol
            LINE (31, 35)-(31, 23), symbolCol
            LINE (31, 23)-(27, 19), symbolCol
        END IF
        IF pulse > 0 THEN
            IF kind = 4 THEN
                edgeCol = _RGB32(77 + 40 * pulse, 150 + 30 * pulse, 80 + 35 * pulse)
            ELSE
                edgeCol = _RGB32(210 + 15 * pulse, 170 + 25 * pulse, 65 + 45 * pulse)
            END IF
            LINE (0, 10)-(10, 0), edgeCol
            LINE (10, 0)-(47, 0), edgeCol
            LINE (47, 0)-(47, 37), edgeCol
            LINE (47, 37)-(37, 47), edgeCol
            LINE (37, 47)-(0, 47), edgeCol
            LINE (0, 47)-(0, 10), edgeCol
            LINE (0, 10)-(37, 10), edgeCol
            LINE (37, 10)-(47, 0), edgeCol
            LINE (37, 10)-(37, 47), edgeCol
        END IF
        NEXT pulse
    NEXT kind
    _DEST previousDest
END SUB

SUB BuildDungImage
    DIM oldDest AS LONG
    oldDest = _DEST
    dungImage = _NEWIMAGE(40, 16, 32)
    _DEST dungImage
    CLS , _RGBA32(0, 0, 0, 0)
    LINE (4, 10)-(35, 15), _RGB32(76, 44, 22), BF
    LINE (8, 6)-(31, 12), _RGB32(110, 67, 32), BF
    LINE (14, 2)-(25, 8), _RGB32(139, 87, 42), BF
    LINE (17, 0)-(22, 3), _RGB32(163, 105, 54), BF
    LINE (10, 7)-(17, 8), _RGB32(153, 96, 47), BF
    _DEST oldDest
END SUB


' Cached procedural HUD faces. Only rebuilt when H changes theme.
SUB BuildHudFaces (faces() AS LONG, themeIndex AS INTEGER, ink AS _UNSIGNED LONG)
    DIM oldDest AS LONG, g AS INTEGER, i AS INTEGER, ticks AS INTEGER
    DIM cx AS DOUBLE, cy AS DOUBLE, ang AS DOUBLE, outerR AS DOUBLE, innerR AS DOUBLE
    DIM tickInk AS _UNSIGNED LONG, labelText AS STRING, lx AS LONG, ly AS LONG
    DIM yy AS LONG, halfSpan AS LONG, labelImg AS LONG
    oldDest = _DEST
    SELECT CASE themeIndex
        CASE 0: ink = _RGB32(255, 165, 46)
        CASE 1: ink = _RGB32(101, 232, 121)
        CASE 2: ink = _RGB32(238, 238, 238)
        CASE 3: ink = _RGB32(89, 186, 255)
    END SELECT
    FOR g = 0 TO 2
        IF faces(g) < -1 THEN _FREEIMAGE faces(g)
        IF g = 0 THEN
            faces(g) = _NEWIMAGE(440, 100, 32)
        ELSE
            faces(g) = _NEWIMAGE(100, 100, 32)
        END IF
        _DEST faces(g)
        CLS , _RGBA32(0, 0, 0, 0)
        _DONTBLEND
        IF g = 0 THEN
            LINE (0, 0)-(439, 99), _RGBA32(8, 12, 16, 191), BF
            LINE (0, 0)-(439, 99), _RGB32(65, 70, 75), B
            LINE (5, 5)-(434, 29), _RGBA32(23, 31, 36, 191), BF
        ELSE
            cx = 35: cy = 50: outerR = 44: ticks = 20
            LINE (0, 1)-(99, 98), _RGBA32(8, 12, 16, 191), BF
            LINE (0, 1)-(99, 98), _RGB32(65, 70, 75), B
        END IF
        _BLEND
        _PRINTMODE _KEEPBACKGROUND
        IF g = 0 THEN
            FOR i = 0 TO 40
                lx = 20 + i * 10
                ly = 42
                IF i MOD 2 = 0 THEN ly = 49
                IF i MOD 4 = 0 THEN ly = 58
                tickInk = ink
                IF i >= 36 THEN tickInk = _RGB32(230, 55, 45)
                LINE (lx, 32)-(lx + (220 - lx) * (ly - 32) / 472, ly), tickInk
                IF i MOD 4 = 0 THEN
                    labelText = LTRIM$(STR$(i * 5))
                    COLOR tickInk
                    _PRINTSTRING (lx - LEN(labelText) * 4, 9), labelText
                END IF
            NEXT i
            COLOR _RGB32(INT(_RED32(ink) * .9), INT(_GREEN32(ink) * .9), INT(_BLUE32(ink) * .9))
            _PRINTSTRING (16, 80), "0"
            _PRINTSTRING (404, 80), "5000"
        ELSE
            FOR i = 0 TO ticks
                ang = (60 - i * 120 / ticks) * PI# / 180
                innerR = outerR - 4
                IF i MOD 5 = 0 THEN innerR = outerR - 9
                tickInk = ink
                IF (g = 1 AND i <= 5) OR (g = 2 AND i <= 3) THEN tickInk = _RGB32(230, 55, 45)
                LINE (cx + COS(ang) * innerR, cy + SIN(ang) * innerR)-(cx + COS(ang) * outerR, cy + SIN(ang) * outerR), tickInk
            NEXT i
            COLOR ink
            IF g = 1 THEN
                _PRINTSTRING (5, 12), "HP"
                _PRINTSTRING (47, 5), "100"
                _PRINTSTRING (47, 79), "0"
            ELSE
                _PRINTSTRING (5, 12), "FUEL"
                _PRINTSTRING (47, 5), "F"
                _PRINTSTRING (47, 79), "E"
            END IF
        END IF
    NEXT g
    _DEST oldDest
END SUB

SUB DrawHudGauge (face AS LONG, px AS LONG, py AS LONG, kind AS INTEGER, pct AS DOUBLE, ink AS _UNSIGNED LONG)
    DIM cx AS DOUBLE, cy AS DOUBLE, ang AS DOUBLE, r AS DOUBLE, needleHalf AS DOUBLE
    DIM labelText AS STRING, needleY AS LONG, needleX AS DOUBLE, halfWidth AS DOUBLE
    IF pct < 0 THEN pct = 0
    IF pct > 100 THEN pct = 100
    cy = py + 50
    IF kind = 0 THEN
        _PUTIMAGE (px, py), face
        cx = px + 20 + pct * 4
        ' All tick and needle axes converge at local (220, 504).
        FOR needleY = 30 TO 72
            needleX = cx + (px + 220 - cx) * (needleY - 32) / 472
            halfWidth = 1 + 2 * (needleY - 30) / 42
            LINE (needleX - halfWidth, py + needleY)-(needleX + halfWidth, py + needleY), ink
        NEXT needleY
        labelText = RIGHT$("000" + LTRIM$(STR$(INT(pct * 2))), 3)
        _PRINTMODE _KEEPBACKGROUND
        COLOR ink
        _PRINTSTRING (px + 220 - LEN(labelText) * 4, py + 80), labelText
        EXIT SUB
    ELSE
        _PUTIMAGE (px, py), face
        cx = px + 35: r = 35
        ang = (60 - pct * 1.2) * PI# / 180
    END IF
    needleHalf = 1
    LINE (cx - needleHalf * SIN(ang), cy + needleHalf * COS(ang))-(cx + COS(ang) * r, cy + SIN(ang) * r), ink
    LINE (cx + needleHalf * SIN(ang), cy - needleHalf * COS(ang))-(cx + COS(ang) * r, cy + SIN(ang) * r), ink
    CIRCLE (cx, cy), 3, ink
    LINE (cx - 2, cy - 2)-(cx + 2, cy + 2), ink, BF
END SUB

SUB DrawRpmNeedle (px AS LONG, py AS LONG, rpm AS DOUBLE, ink AS _UNSIGNED LONG)
    DIM axisX AS DOUBLE, needleX AS DOUBLE, needleY AS LONG, halfWidth AS DOUBLE
    DIM rpmInk AS _UNSIGNED LONG
    rpmInk = _RGB32(INT(_RED32(ink) * .9), INT(_GREEN32(ink) * .9), INT(_BLUE32(ink) * .9))
    IF rpm < 0 THEN rpm = 0
    IF rpm > 5000 THEN rpm = 5000
    axisX = px + 20 + rpm * .08
    ' Same virtual convergence point as the speed scale; tip points up.
    FOR needleY = 48 TO 69
        needleX = axisX + (px + 220 - axisX) * (needleY - 32) / 472
        halfWidth = 1 + 2 * (needleY - 48) / 21
        LINE (needleX - halfWidth, py + needleY)-(needleX + halfWidth, py + needleY), rpmInk
    NEXT needleY
END SUB

SUB PlayWgtFx (fxSlot AS INTEGER)
    IF audioH(fxSlot) > 0 AND sfxLevel > 0 THEN _SNDPLAYCOPY audioH(fxSlot), sfxLevel / 100
END SUB


FUNCTION RaceTimeText$ (seconds AS DOUBLE)
    DIM ticks AS _INTEGER64, mins AS _INTEGER64
    DIM mm AS STRING
    ticks = INT(seconds * 100 + .5)
    mins = ticks \ 6000
    mm = LTRIM$(STR$(mins))
    IF LEN(mm) < 2 THEN mm = "0" + mm
    RaceTimeText$ = mm + ":" + RIGHT$("0" + LTRIM$(STR$((ticks \ 100) MOD 60)), 2) + "." + RIGHT$("0" + LTRIM$(STR$(ticks MOD 100)), 2)
END FUNCTION

SUB InsertTrackScore (track AS INTEGER, player AS STRING, seconds AS DOUBLE, stamp AS STRING)
    DIM grp AS INTEGER, scoreRankIdx AS INTEGER, j AS INTEGER
    IF track = 5 THEN
        grp = 1
    ELSEIF track = 20 THEN
        grp = 2
    ELSE
        EXIT SUB
    END IF
    IF seconds <= 0 OR LEN(stamp) <> 19 THEN EXIT SUB
    FOR scoreRankIdx = 1 TO 3
        IF topStamp(grp, scoreRankIdx) = "" OR seconds < topTime(grp, scoreRankIdx) OR (seconds = topTime(grp, scoreRankIdx) AND stamp < topStamp(grp, scoreRankIdx)) THEN
            FOR j = 3 TO scoreRankIdx + 1 STEP -1
                topTime(grp, j) = topTime(grp, j - 1)
                topUser(grp, j) = topUser(grp, j - 1)
                topStamp(grp, j) = topStamp(grp, j - 1)
            NEXT
            topTime(grp, scoreRankIdx) = seconds
            topUser(grp, scoreRankIdx) = player
            topStamp(grp, scoreRankIdx) = stamp
            EXIT FOR
        END IF
    NEXT
END SUB

SUB LoadTrackScores
    DIM f AS INTEGER, track AS INTEGER, player AS STRING, seconds AS DOUBLE, points AS INTEGER, stamp AS STRING, header AS STRING
    IF NOT _FILEEXISTS("WGT_HighScores.csv") THEN EXIT SUB
    f = FREEFILE
    OPEN "WGT_HighScores.csv" FOR INPUT AS #f
    IF NOT EOF(f) THEN LINE INPUT #f, header
    DO WHILE NOT EOF(f)
        INPUT #f, track, player, seconds, points, stamp
        CALL InsertTrackScore(track, player, seconds, stamp)
    LOOP
    CLOSE #f
END SUB

SUB SaveTrackScore (track AS INTEGER, seconds AS DOUBLE, points AS LONG, recordFlag AS INTEGER)
    DIM f AS INTEGER, grp AS INTEGER, player AS STRING, stamp AS STRING, d AS STRING, t AS STRING
    DIM roundedTime AS DOUBLE, needsHeader AS INTEGER
    roundedTime = INT(seconds * 100 + .5) / 100
    player = ENVIRON$("USERNAME")
    IF player = "" THEN player = "Player"
    d = DATE$: t = TIME$
    IF DATE$ <> d THEN d = DATE$: t = TIME$
    stamp = RIGHT$(d, 4) + "-" + LEFT$(d, 2) + "-" + MID$(d, 4, 2) + " " + t
    IF track = 5 THEN grp = 1 ELSE grp = 2
    recordFlag = (topStamp(grp, 1) = "" OR roundedTime < topTime(grp, 1))
    needsHeader = NOT _FILEEXISTS("WGT_HighScores.csv")
    f = FREEFILE
    OPEN "WGT_HighScores.csv" FOR APPEND AS #f
    IF LOF(f) = 0 THEN needsHeader = -1
    IF needsHeader THEN PRINT #f, "Track_km,Username,Time_s,ChickPoints,DateTime"
    WRITE #f, track, player, roundedTime, points, stamp
    CLOSE #f
    CALL InsertTrackScore(track, player, roundedTime, stamp)
END SUB
