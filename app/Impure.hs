module Impure where 

import Graphics.Gloss (Picture (Pictures, Bitmap), play, scale, Point, bitmapSize, BitmapData)
import Graphics.Gloss.Data.Bitmap (loadBMP)
import OurData
import Pure
import Data.Char (generalCategory)

displayWidth = 800;
displayHeight = 400;

generalSize = 1
playerHeight = 40
playerWidth = 20
platformHeigt = 20 * generalSize
platformWidth = 100 * generalSize 
playerPicture = loadBMP "images/Mario.bmp"
tilePicture = loadBMP "images/Tile.bmp"

initialGameState :: GameState
initialGameState =
    let player1 = CPlayer
            { playerDataObject = CDataObject
                { dataObjectLocation = (0, 0)
                , dataObjectSpeed = (0, 30)
                , dataObjectMass = 0.1
                , bodyHitBox = CHitbox (Rectangle (-10, 25) (10, 35)) Physical
                }
            , playerLives = intToLives 3
            }

        enemies =
            [ CEnemy
                { enemyDataObject = CDataObject
                    { dataObjectLocation = (200, 0)
                    , dataObjectSpeed = (0, 0)
                    , dataObjectMass = 1
                    , bodyHitBox = CHitbox (Rectangle (-10, -20) (10, 20)) Physical
                    }
                , enemyType = EnemyA
                , enemyLives = intToLives 2
                }
            , CEnemy
                { enemyDataObject = CDataObject
                    { dataObjectLocation = (-250, 50)
                    , dataObjectSpeed = (0, 0)
                    , dataObjectMass = 1
                    , bodyHitBox = CHitbox (Rectangle (-10, -20) (10, 20)) Physical
                    }
                , enemyType = EnemyB
                , enemyLives = intToLives 3
                }
            ]

        platforms =
            [createPlatform (0,0)]

        portals =
            ( Nothing
            , Nothing
            )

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
                           CPictureObject{picture = (scaleToObject tilePicture (platformNoDataObject (createPlatform (0,0)))), name = "tile"}]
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
 (CDataObject point (0, 0) 0 (CHitbox (Rectangle (vectorAdd point (-platformWidth / 2, -platformHeigt / 2)) 
                                            (vectorAdd point (platformWidth / 2, platformHeigt / 2))) Physical))