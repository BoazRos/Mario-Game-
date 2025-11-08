module Impure where 

import Graphics.Gloss (Picture (Pictures), play)
import Graphics.Gloss.Data.Bitmap (loadBMP)
import OurData
    
displayWidth = 800;
displayHeight = 400;
playerPicture = loadBMP "images/Mario.bmp"
tilePicture = loadBMP "images/Tile.bmp"

initialGameState :: GameState
initialGameState =
    let player1 = CPlayer
            { playerDataObject = CDataObject
                { dataObjectLocation = (0, 0)
                , dataObjectSpeed = (0, 0)
                , dataObjectMass = 1
                , bodyHitBox = CHitbox (Rectangle (-10, -20) (10, 20)) Physical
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
            [ CPlatformNormal (CDataObject (0, -100) (0, 0) 0 (CHitbox (Rectangle (-400, -10) (400, 10)) Physical))
            , CPlatformBreakable (CDataObject (150, -50) (0, 0) 0 (CHitbox (Rectangle (-50, -10) (50, 10)) Physical)) (intToLives 3)
            ]

        portals =
            ( Just (CPortal (CDataObject (400, -80) (0, 0) 0 (CHitbox (Circle (0,0) 15) Ethereal)) PortalA)
            , Just (CPortal (CDataObject (-400, 100) (0, 0) 0 (CHitbox (Circle (0,0) 15) Ethereal)) PortalB)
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
            , picturess = [CPictureObject{picture = playerPicture, name = "player"} , CPictureObject{picture = tilePicture, name = "tile"}]
            }


-- initialGameState :: GameState
-- initialGameState = CGameState
--   { player     = CPlayer { 
--         playerDataObject = CDataObject{
--             dataObjectLocation = (0, 0),
--             dataObjectSpeed = (0, 0),
--             dataObjectMass = 1,
--             bodyHitBox = CHitbox 
--                 (Circle (0, 0) 1)
--                 (Ethereal)
--         },
--         playerLives = (CLives 3)
--     }
--   , enemies    = []
--   , platforms  = []
--   , portals    = (Nothing, Nothing)  -- tijdelijke placeholder
--   , level      = Level1                           -- standaard level
--   , projectile = []
--   , time       = 0
--   , picturess   = playerPicture
--   }

