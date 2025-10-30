module Impure where 

import Graphics.Gloss (Picture, play)
import Graphics.Gloss.Data.Bitmap (loadBMP)
import OurData
    
displayWidth = 800;
displayHeight = 400;
playerPicture = "images/Mario.png"

display :: GameState
display = undefined

initialGameState :: GameState
initialGameState = CGameState
  { player     = CPlayer { 
        playerDataObject = CDataObject{
            dataObjectLocation = (0, 0),
            dataObjectSpeed = (0, 0),
            dataObjectMass = 1,
            bodyHitBox = CHitbox 
                (Circle (0, 0) 1)
                (Ethereal)
        },
        playerLives = (CLives 3)
    }
  , enemies    = []
  , platforms  = []
  , portals    = (Nothing, Nothing)  -- tijdelijke placeholder
  , level      = Level1                           -- standaard level
  , projectile = []
  , time       = CTime 0
  }

loadPlayerPicture :: String -> IO Picture
loadPlayerPicture = loadBMP 

