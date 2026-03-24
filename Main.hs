import Data.List (transpose)
import System.IO (hFlush, hSetBuffering, hSetEcho, stdin, stdout, BufferMode(NoBuffering))


-- Horizontal resolution in terminal columns.
screenWidth :: Double
screenWidth = 900

-- Vertical resolution in terminal rows.
screenHeight :: Int
screenHeight = 200

-- Entire player/camera state plus the active map.
data GameState = GameState
  { playerX :: Double,
    playerY :: Double,
    directionX :: Double,
    directionY :: Double,
    planeX :: Double,
    planeY :: Double,
    initialMap :: [[Int]],
    time :: Int
  }

-- Per-column ray direction after projecting the camera plane.
data RaysCast = RaysCast
  { rayDirX :: Double,
    rayDirY :: Double
  }

-- Working state for the DDA grid walk.
-- This bundles everything needed to step a ray through the map until it hits a wall.
data DDAData = DDAData
  { rayDirXValue :: Double,
    rayDirYValue :: Double,
    sideDistanceX :: Double,
    sideDistanceY :: Double,
    deltaDistX :: Double,
    deltaDistY :: Double,
    stepX :: Int,
    stepY :: Int,
    side :: Int,
    mapX :: Int,
    mapY :: Int
  }

-- Initial player position and viewing direction.
-- The camera plane controls field-of-view; 0.66 is the classic LodeV-style value.
initialState :: GameState
initialState = GameState
  { playerX = 16,
    playerY = 17,
    directionX = -1,
    directionY = 0,
    planeX = 0,
    planeY = 0.66,
    initialMap = worldMap,
    time = 0
  }

-- Forward/backward movement amount per key press.
moveSpeed :: Double
moveSpeed = 0.5

-- Rotation amount in radians per key press.
rotSpeed :: Double
rotSpeed = 0.125

-- Shared texture dimensions.
wallTextureWidth :: Int
wallTextureWidth = 32

wallTextureHeight :: Int
wallTextureHeight = 32

-- Classic brick wall, hand-typed 32x32.
-- Row height 8px, brick width 15px, staggered every other row.
-- 'g' mortar, 'l' top highlight, 'f' brick face, 'b' shadow, 'd' dark edge.
-- Texture designed by AI
wallTexture :: [[Char]]
wallTexture =
  [ "gggggggggggggggggggggggggggggggg"  -- y=0  mortar
  , "glllllllllllllllglllllllllllllll"  -- y=1  top highlight
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=2  face
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=3
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=4
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=5
  , "gdddddddddddddddgddddddddddddddd"  -- y=6  shadow
  , "gdddddddddddddddgddddddddddddddd"  -- y=7
  , "gggggggggggggggggggggggggggggggg"  -- y=8  mortar (staggered row)
  , "llllllllglllllllllllllllglllllll"  -- y=9  highlight
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=10 face
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=11
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=12
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=13
  , "ddddddddgdddddddddddddddgddddddd"  -- y=14 shadow
  , "ddddddddgdddddddddddddddgddddddd"  -- y=15
  , "gggggggggggggggggggggggggggggggg"  -- y=16 mortar
  , "glllllllllllllllglllllllllllllll"  -- y=17 highlight
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=18 face
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=19
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=20
  , "glfffffffffffbbdglfffffffffffbbd"  -- y=21
  , "gdddddddddddddddgddddddddddddddd"  -- y=22 shadow
  , "gdddddddddddddddgddddddddddddddd"  -- y=23
  , "gggggggggggggggggggggggggggggggg"  -- y=24 mortar (staggered row)
  , "llllllllglllllllllllllllglllllll"  -- y=25 highlight
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=26 face
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=27
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=28
  , "fffffbbdglfffffffffffbbdglffffff"  -- y=29
  , "ddddddddgdddddddddddddddgddddddd"  -- y=30 shadow
  , "ddddddddgdddddddddddddddgddddddd"  -- y=31
  ]


-- World layout.
-- 0 means empty space.
-- Non-zero values are solid tiles; they can later be used for different wall families.
-- World layout designed by AI
worldMap ::[[Int]]
worldMap = [
  [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1],
  [1, 0, 0, 0, 0, 0, 2, 0, 0, 0, 3, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 4, 0, 1, 0, 2, 0, 1, 0, 0, 0, 3, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 3, 0, 0, 0, 1, 0, 4, 0, 1, 0, 0, 2, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 4, 1, 0, 0, 0, 1, 0, 0, 0, 0, 2, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 2, 0, 1, 0, 3, 0, 1, 0, 4, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1],
  [1, 1, 1, 1, 1, 1, 2, 0, 0, 0, 3, 1, 1, 1, 1, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 1],
  [1, 0, 2, 0, 0, 0, 1, 0, 0, 0, 1, 0, 3, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 1, 1, 1, 1, 2, 1, 0, 3, 1, 1, 0, 4, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1],
  [1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1],
  [1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
    ]

-- Convert a screen x coordinate into a camera-space ray.
-- The expression `(2 * x / screenWidth - 1)` maps the column into the range [-1, 1].
rayCast :: GameState -> Double -> RaysCast
rayCast gs x = 
    RaysCast (directionX gs + planeX gs * (2 * x / screenWidth - 1)) 
    (directionY gs + planeY gs * (2 *  x / screenWidth - 1)) 

-- Distance between crossings of successive vertical or horizontal grid lines.
-- A zero direction would divide by zero, so treat it as effectively infinite.
deltaDist :: Double -> Double
deltaDist 0 = 1e30
deltaDist d = abs (1 / d)

-- Choose whether the ray steps left or right in map space, and precompute its x delta distance.
calcStepX :: RaysCast -> (Int,Double)
calcStepX rays 
        | rayDirX rays < 0 = (-1, deltaDist (rayDirX rays))
        | otherwise = (1, deltaDist (rayDirX rays))

-- Choose whether the ray steps up or down in map space, and precompute its y delta distance.
calcStepY :: RaysCast -> (Int,Double)
calcStepY rays
        | rayDirY rays < 0 = (-1, deltaDist (rayDirY rays))
        | otherwise = (1, deltaDist (rayDirY rays))

-- Initial x-side distance from the player to the first vertical grid boundary the ray will cross.
initialX :: RaysCast -> GameState -> Double
initialX rays gameState
    | rayDirX rays < 0 = (playerX gameState - fromIntegral currentMapX) * deltaDist (rayDirX rays)
    | otherwise = (fromIntegral (currentMapX + 1) - playerX gameState) * deltaDist (rayDirX rays)
    where
      currentMapX = floor (playerX gameState) :: Int

-- Initial y-side distance from the player to the first horizontal grid boundary the ray will cross.
initialY :: RaysCast -> GameState -> Double
initialY rays gameState
    | rayDirY rays < 0 = (playerY gameState - fromIntegral currentMapY) * deltaDist (rayDirY rays)
    | otherwise = (fromIntegral (currentMapY + 1) - playerY gameState) * deltaDist (rayDirY rays)
    where
      currentMapY = floor (playerY gameState) :: Int

-- Test whether the DDA has entered a solid tile.
-- Returns 0 for empty space, 1 for a wall tile, and 2 for out-of-bounds.
hit :: [[Int]] -> Int -> Int -> Int
hit wm hitMapX hitMapY
  | hitMapY < 0 || hitMapY >= length wm = 2
  | hitMapX < 0 || hitMapX >= length (head wm) = 2
  | (wm !! hitMapY) !! hitMapX > 0 = 1
  | otherwise = 0

-- Safe map lookup used after a hit, defaulting out-of-bounds to a wall value.
mapValueAt :: [[Int]] -> Int -> Int -> Int
mapValueAt wm mx my
  | my < 0 || my >= length wm = 1
  | mx < 0 || mx >= length (head wm) = 1
  | otherwise = (wm !! my) !! mx


-- Build the initial DDA state for one screen column.
-- This captures the ray direction, map cell, step direction, and initial side distances.
initialDDAData :: GameState -> Double -> DDAData
initialDDAData gameState screenX =
  DDAData
    { rayDirXValue = rayDirX rays,
      rayDirYValue = rayDirY rays,
      sideDistanceX = initialX rays gameState,
      sideDistanceY = initialY rays gameState,
      deltaDistX = deltaX,
      deltaDistY = deltaY,
      stepX = stepXDir,
      stepY = stepYDir,
      side = 0,
      mapX = floor (playerX gameState),
      mapY = floor (playerY gameState)
    }
  where
    rays = rayCast gameState screenX
    (stepXDir, deltaX) = calcStepX rays
    (stepYDir, deltaY) = calcStepY rays


  -- Classic DDA loop.
  -- At each step, move to whichever next grid boundary is closer.
  -- Stop when a wall tile or the edge of the map is reached.
dDA :: GameState -> DDAData -> DDAData
dDA gameState dda
    | hit (initialMap gameState) currentMapX currentMapY == 1 = dda
    | hit (initialMap gameState) currentMapX currentMapY == 2 = dda { side = 2 }
    | currentSideDistanceX < currentSideDistanceY =
        dDA gameState dda
          { mapX = currentMapX + stepX dda,
            sideDistanceX = currentSideDistanceX + deltaDistX dda,
            side = 0
          }
    | otherwise =
        dDA gameState dda
          { mapY = currentMapY + stepY dda,
            sideDistanceY = currentSideDistanceY + deltaDistY dda,
            side = 1
          }
    where
        currentMapX = mapX dda
        currentMapY = mapY dda
        currentSideDistanceX = sideDistanceX dda
        currentSideDistanceY = sideDistanceY dda

      -- Cast one ray per screen column and compute the information needed to draw it.
      -- The tuple contains:
      --   1. perpendicular wall distance
      --   2. which side was hit (0=x-side, 1=y-side, 2=out-of-bounds)
      --   3. wall type from the map
      --   4. x coordinate into the wall texture
wallDistance :: GameState -> Double -> [(Double, Int, Int, Int)]
wallDistance gs x
  | x <= 0 = []
  | otherwise = (perpWallDist, hitSide, wallType, wallXTexture) : wallDistance gs (x - 1)
  where
    ddaStart = initialDDAData gs x
    ddaEnd = dDA gs ddaStart
    hitSide = side ddaEnd
    wallType = mapValueAt (initialMap gs) (mapX ddaEnd) (mapY ddaEnd)
    -- `wallX` is the exact point on the wall where the ray hit.
    -- For a vertical wall we use the y coordinate, and for a horizontal wall we use x.
    wallX = 
      if hitSide == 0 then playerY gs + perpWallDist * rayDirYValue ddaEnd
      else playerX gs + perpWallDist * rayDirXValue ddaEnd
    -- Keep only the fractional part so it lands inside a single texture tile.
    wallXFrac = wallX - fromIntegral (floor wallX :: Int)
    -- Mirror the texture on some faces so adjacent sides do not appear reversed.
    wallXTexture =
      if hitSide == 0 && rayDirXValue ddaEnd > 0 || hitSide == 1 && rayDirYValue ddaEnd < 0 then wallTextureWidth - 1 - floor (wallXFrac * fromIntegral wallTextureWidth)
      else floor (wallXFrac * fromIntegral wallTextureWidth)


    -- Perpendicular distance avoids fisheye distortion.
    perpWallDist =
      if hitSide == 0
        then sideDistanceX ddaEnd - deltaDistX ddaEnd
        else sideDistanceY ddaEnd - deltaDistY ddaEnd


-- Build the final frame by rendering each vertical slice, then transposing the list so it prints row-by-row.
matrixMaker :: [(Double, Int, Int, Int)] -> String
matrixMaker distances =
  unlines $ map concat $ transpose [lineMaker dist hitSide wallType wallXTexture screenHeight | (dist, hitSide, wallType, wallXTexture) <- distances]

-- Map symbolic texture cells to ANSI background colors.
-- `hitSide` darkens walls hit from the y-side to give simple directional lighting.
textureColor :: Int -> Char -> String
textureColor _       'g' = "\ESC[48;5;240m"                                              -- mortar: medium grey
textureColor hitSide 'l' = if hitSide == 0 then "\ESC[48;5;181m" else "\ESC[48;5;167m"  -- top highlight: pink-tan / mid red
textureColor hitSide 'f' = if hitSide == 0 then "\ESC[48;5;167m" else "\ESC[48;5;131m"  -- brick face: muted red / dark red
textureColor hitSide 'b' = if hitSide == 0 then "\ESC[48;5;131m" else "\ESC[48;5;88m"   -- shadow: dark red / near-black red
textureColor hitSide 'd' = if hitSide == 0 then "\ESC[48;5;88m"  else "\ESC[48;5;52m"   -- dark edge: very dark red
textureColor hitSide _   = if hitSide == 0 then "\ESC[48;5;167m" else "\ESC[48;5;131m"

-- Render one vertical column of the world.
-- Each entry in the resulting list is one terminal cell, already colored and reset.
lineMaker :: Double -> Int -> Int -> Int -> Int -> [String]
lineMaker dist hitSide _wallType wallXTexture height = [pixel y | y <- [0 .. height - 1]]
  where
    -- Taller walls correspond to smaller distances.
    lineHeight = max 1 (floor (fromIntegral screenHeight / max dist 0.0001))
    -- Raw unclamped start is kept so close-up walls can still sample the correct part of the texture.
    drawStartRaw = (height - lineHeight) `div` 2
    drawStart = max 0 drawStartRaw
    drawEnd = min (height - 1) (drawStart + lineHeight - 1)
    textureStep :: Double
    -- Number of texture rows advanced per terminal row.
    textureStep = fromIntegral wallTextureHeight / fromIntegral lineHeight
    -- AI helped to debug when the wall was taller than the screen.
    -- When the wall is taller than the screen, drawStartRaw is negative
    -- and we must offset into the texture by that many steps.
    texYOffset :: Double
    texYOffset = if drawStartRaw < 0 then fromIntegral (-drawStartRaw) * textureStep else 0
    -- Clamp x to the texture width so indexing is always safe.
    textureX = max 0 (min (wallTextureWidth - 1) wallXTexture)
    -- Convert screen y into a texture y coordinate, accounting for any clipped top section.
    textureYFor y = floor (texYOffset + fromIntegral (y - drawStart) * textureStep) `mod` wallTextureHeight
    -- Each pixel is either ceiling, wall texel, or floor.
    pixel y
      | y >= drawStart && y <= drawEnd =
          let textureY = textureYFor y
              textureCell = (wallTexture !! textureY) !! textureX
          in textureColor hitSide textureCell ++ " " ++ "\ESC[0m"
      | y < drawStart = "\ESC[40m \ESC[0m"    -- ceiling: black
      | y > drawEnd = "\ESC[47m \ESC[0m"    -- floor: light grey
      | otherwise = "\ESC[100m \ESC[0m"

          
-- Update the game state in response to one key press.
-- `w` and `s` move forward/backward, `a` and `d` rotate.
processInput :: Char -> GameState -> GameState
processInput 'w' gameState = gameState { playerX = playerX gameState + directionX gameState * moveSpeed, playerY = playerY gameState + directionY gameState * moveSpeed }
processInput 's' gameState = gameState { playerX = playerX gameState - directionX gameState * moveSpeed, playerY = playerY gameState - directionY gameState * moveSpeed }
processInput 'd' gameState = gameState { directionX = directionX gameState * cos rotSpeed - directionY gameState * sin rotSpeed, directionY = directionX gameState * sin rotSpeed + directionY gameState * cos rotSpeed, planeX = planeX gameState * cos rotSpeed - planeY gameState * sin rotSpeed, planeY = planeX gameState * sin rotSpeed + planeY gameState * cos rotSpeed }
processInput 'a' gameState = gameState { directionX = directionX gameState * cos (-rotSpeed) - directionY gameState * sin (-rotSpeed), directionY = directionX gameState * sin (-rotSpeed) + directionY gameState * cos (-rotSpeed), planeX = planeX gameState * cos (-rotSpeed) - planeY gameState * sin (-rotSpeed), planeY = planeX gameState * sin (-rotSpeed) + planeY gameState * cos (-rotSpeed) }
processInput _ gameState = gameState

-- Main loop:
--   1. cast all rays
--   2. build the frame
--   3. clear the terminal and draw
--   4. read one key and update state
game :: GameState -> IO ()
game state = do
  let distances = wallDistance state screenWidth
  let frame = matrixMaker distances
  putStr "\ESC[2J\ESC[3J\ESC[H"
  hFlush stdout
  putStr $ frame ++ "\ESC[40;97mPlease zoom out(w/a/s/d to move, q to quit)\n\ESC[0m"
  input <- getChar
  if input /= 'q'
    then game (processInput input state)
    else putStr "\ESC[?25h"
  
-- Configure terminal input for immediate keypresses, then start the game.
main :: IO ()
main = do
  hSetBuffering stdin NoBuffering
  hSetEcho stdin False
  game initialState

