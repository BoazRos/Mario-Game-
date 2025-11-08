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
import Pure

displayWidth = 800;
displayHeight = 400;

generalSize = 2
playerHeight = 20 * generalSize
playerWidth = 10 * generalSize 
enemyHeight = 20 * generalSize
enemyWidth = 10 * generalSize
platformHeight = 10 * generalSize
platformWidth = 100 * generalSize 


playerPicture = loadBMP "images/Mario.bmp"
tilePicture = loadBMP "images/Tile.bmp"
enemyPicture = loadBMP "images/gumba.bmp"


initialGameState :: GameState
initialGameState =
    let player1 = createPlayer (0, 50)
        enemies = [createEnemy (-30, 50) EnemyA, createEnemy (30, 50) EnemyA]
        platforms = [createPlatform (0,0)]
        portals =( Nothing, Nothing)
        level = Level1
        projectiles = []
        time = 0

    in CGameState
            { player = player1
            , enemies = enemies
            , platforms = platforms
            , portals = portals
            , level = level
            , projectiles = projectiles
            , time = time
            , picturess = [CPictureObject{picture = (scaleToObject playerPicture (playerDataObject player1)), name = "player"} , 
                           CPictureObject{picture = (scaleToObject tilePicture (platformNoDataObject (createPlatform (0,0)))), name = "tile"} , 
                           CPictureObject{picture = (scaleToObject enemyPicture (enemyDataObject (createEnemy (0,0) EnemyA))), name = "enemy"}
                           ]
            }

scaleIO :: Float -> IO Picture -> IO Picture  
scaleIO f pictureIO = do 
 picture <- pictureIO
 return (scale f f picture)

scaleToObject :: IO Picture -> DataObject -> IO Picture
scaleToObject pictureIO object = do
    picture <- pictureIO
    let scaler = (getPictureScaler picture object)
     in return (scale (fst scaler) (snd scaler) picture)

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

createPlayer :: Point -> Player
createPlayer point = CPlayer (CDataObject point (0, 0) 0.1 (CHitbox (Rectangle (vectorAdd point (-playerWidth / 2, -playerHeight / 2)) 
  (vectorAdd point (playerWidth/ 2, playerHeight / 2))) Physical)) 3

createEnemy :: Point -> EnemyType -> Enemy
createEnemy point t = CEnemy (CDataObject point (0, 0) 0.1 (CHitbox (Rectangle (vectorAdd point (-enemyWidth / 2, -enemyHeight / 2)) 
  (vectorAdd point (enemyWidth / 2, enemyHeight/ 2))) Physical)) t 3