module Impure where 

import Graphics.Gloss (Picture (Pictures, Bitmap), play, scale, Point, bitmapSize, BitmapData)
import Graphics.Gloss.Data.Bitmap (loadBMP)
import OurData
    ( intToLives,
      DataObject(..),
      Enemy(CEnemy, enemyLives, enemyDataObject, enemyType),
      EnemyType(EnemyB, EnemyA),
      GameState(..),
      Hitbox(CHitbox),
      HitboxType(Physical),
      Level(Level1),
      Platform(CPlatformNormal, platformNoDataObject),
      Player(..),
      Shape(..),
      PictureObject(CPictureObject, name, picture),
      Player)
import System.Random

displayWidth = 800;
displayHeight = 400;

generalSize = 2
playerHeight = 20 * generalSize
playerWidth = 10 * generalSize 
enemyHeight = 20 * generalSize
enemyWidth = 10 * generalSize
platformHeight = 10 * generalSize
platformWidth = 100 * generalSize 
floorHeight = 50 * generalSize
floorWidth = 200
flagHeight = 60 * generalSize
flagWidth = 20 * generalSize

-- initialGameState :: GameState
-- initialGameState = 
--     CGameState
--         { player      = createPlayer (0, 20)
--         , enemies     = [createEnemy (-60, 20) EnemyA, createEnemy (60, 20) EnemyA]
--         , platforms   = [] ++ createBigFloor (0, -150) ++ createBigFloor (0, -250)
--         , portals     = (Nothing, Nothing)
--         , level       = Level1
--         , projectiles = []
--         , time        = 0
--         , picturess   = []
--         , deltaTime   = 0
--         , pressedKeys = []
--         , paused = False
--         }

initialGameState :: StdGen -> GameState
initialGameState gen = let (pX, g1)  = randomR (-200, 200) gen
                           (e1x, g2) = randomR (0, 400) g1
                           (e2x, _) = randomR (200, 600) g2
    in
    CGameState
        { player      = createPlayer (pX, 20)
        , enemies     = [createEnemy (e1x, 20) EnemyA, createEnemy (e2x, 20) EnemyA, createEnemy (1005, 20) EnemyA]
        , platforms   = [createPlatform (20,20), createPlatform (1000,10), createPlatform (1100,100)] ++ createBigFloor (0, -150) ++ createBigFloor (0, -250)
        , portals     = (Nothing, Nothing)
        , level       = Level1
        , projectiles = []
        , time        = 0
        , picturess   = []
        , deltaTime   = 0
        , pressedKeys = []
        , paused      = False
        , flag        = createFlag (300, -100 + flagHeight / 2)
        }

scaleToObject :: Picture -> DataObject -> Picture
scaleToObject picture object = 
    let scaler = (getPictureScaler picture object)
     in (scale (fst scaler) (snd scaler) picture)

getPictureScaler :: Picture -> DataObject -> Point
getPictureScaler (Bitmap bitmapData) (CDataObject _ _ _ (CHitbox shape _)) = 
 let devisorX = fst (getSize shape)
     devisorY = snd (getSize shape)
 in (\(a, b) -> ((devisorX /fromIntegral a), (devisorY / fromIntegral b))) (bitmapSize bitmapData)
getPictureScaler _ _ = error "getPictureScaler error: Only use bitmaps!"

getSize :: Shape -> Point
getSize (Rectangle p1 p2) = (fst p2 - fst p1, snd p2 - snd p1)
getSize (Circle p1 r) = (r, r)

createPlatform :: Point -> Platform
createPlatform point = CPlatformNormal 
 (CDataObject point (0, 0) 0 (CHitbox (Rectangle (vectorAdd point (-platformWidth / 2, -platformHeight / 2)) 
  (vectorAdd point (platformWidth / 2, platformHeight / 2))) Physical))

createFloor ::  Point -> Platform
createFloor point = CPlatformNormal 
 (CDataObject point (0, 0) 0 (CHitbox (Rectangle (vectorAdd point (-floorWidth / 2, -floorHeight/ 2)) 
  (vectorAdd point (floorWidth / 2, floorHeight / 2))) Physical))

createPlayer :: Point -> Player
createPlayer point = CPlayer (CDataObject point (0, 0) 20 (CHitbox (Rectangle (vectorAdd point (-playerWidth / 2, -playerHeight / 2)) 
  (vectorAdd point (playerWidth/ 2, playerHeight / 2))) Physical)) 2 0

createEnemy :: Point -> EnemyType -> Enemy
createEnemy point t = CEnemy (CDataObject point (0, 0) 20 (CHitbox (Rectangle (vectorAdd point (-enemyWidth / 2, -enemyHeight / 2)) 
  (vectorAdd point (enemyWidth / 2, enemyHeight/ 2))) Ethereal)) t 3

createBigFloor :: Point -> [Platform]
createBigFloor point = [createFloor (x * floorWidth + fst point, snd point) | x <- [-10..100]]

createFlag :: Point -> Flag
createFlag point = CFlag (CDataObject point (0, 0) 0 (CHitbox (Rectangle (vectorAdd point (-flagWidth / 2, -flagHeight / 2)) 
  (vectorAdd point (flagWidth / 2, flagHeight/ 2))) Physical)) False

vectorAdd :: Point -> Point -> Point
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)