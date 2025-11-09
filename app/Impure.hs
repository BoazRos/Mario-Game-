module Impure where 

import Graphics.Gloss (Picture (Pictures, Bitmap), play, scale, Point, bitmapSize, BitmapData)
import Graphics.Gloss.Data.Bitmap (loadBMP)
import OurData
import System.Random

generalSize           = 2                 :: Float
playerHeight          = 20  * generalSize :: Float
playerWidth           = 10  * generalSize :: Float
playerAnimationWidth  = 50  * generalSize :: Float
playerAnimationHeight = 50  * generalSize :: Float
enemyHeight           = 20  * generalSize :: Float
enemyWidth            = 10  * generalSize :: Float
platformHeight        = 10  * generalSize :: Float
platformWidth         = 100 * generalSize :: Float 
floorHeight           = 50  * generalSize :: Float
floorWidth            = 200               :: Float
flagHeight            = 60  * generalSize :: Float
flagWidth             = 20  * generalSize :: Float

initialGameState :: StdGen -> GameState
initialGameState gen = let (pX, g1)   = randomR (-200, 200)  gen
                           (e1x, g2)  = randomR (0, 800)     g1
                           (e2x, g3)  = randomR (800, 1600)  g2
                           (e3x, g4)  = randomR (1200, 2000) g3
                           (p1x, g5)  = randomR (-20, 50)    g4
                           (p2x, g6)  = randomR (800, 1500)  g5
                           (p3x, g7)  = randomR (800, 1500)  g6
                           (e4x, g8)  = randomR (2100, 2700) g7
                           (e5x, g9)  = randomR (3300, 3900) g8
                           (e6x, g10) = randomR (800, 3500)  g9
                           (p4x, g11) = randomR (1200, 2000) g10
                           (p5x, g12) = randomR (2200, 3700) g11
                           (p6x, _)   = randomR (2200, 3700) g12
    in
    CGameState
        { player      = createPlayer (pX, 20)
        , enemies     = [createEnemy (e1x, 20) EnemyB, createEnemy (e2x, 20) EnemyA, createEnemy (e3x, 20) EnemyA, createEnemy (e4x, 20) EnemyB, createEnemy (e5x, 20) EnemyB, createEnemy (e6x, 20) EnemyA]
        , platforms   = [createPlatform (p1x,20), createPlatform (p2x,10), createPlatform (p3x,100), createPlatform (p4x,25), createPlatform (p5x,50), createPlatform (p6x,100)] ++ createBigFloor (0, -150) ++ createBigFloor (0, -250)
        , time        = 0
        , picturess   = []
        , deltaTime   = 0
        , pressedKeys = []
        , paused      = False
        , flag        = createFlag (4000, -100 + flagHeight / 2)
        }

-- Scale a image to the size of an object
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
getSize (Circle _ r) = (r, r)


-- Create functions create a new instance of the objects in the game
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

createPlayerA :: Point -> Player
createPlayerA point = CPlayer (CDataObject point (0, 0) 20 (CHitbox (Rectangle (vectorAdd point (-playerAnimationWidth / 2, -playerAnimationHeight / 2)) 
  (vectorAdd point (playerAnimationWidth/ 2, playerAnimationHeight / 2))) Physical)) 2 0

vectorAdd :: Point -> Point -> Point
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)