{-# language NamedFieldPuns #-}
{-
Vragen voor TA's
- Feedback over picture
- Feedback over typeclasses (geen gravity type)
-}

module Main where
import OurData
import Impure
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import Pure (addSpeed, updateState, updatePicture, vectorAdd, vectorMult)

_screenWidth = 800
_screenHeight = 400
_display = InWindow "Window" (_screenWidth, _screenHeight) (300, 300)
_color = makeColor 255 255 255 255  
_playerSpeed = 5
_playerSpeedHorizontal = (_playerSpeed, 0)
_playerSpeedVertical = (0, _playerSpeed * 10)

main :: IO ()
main = do
    (playerPic, tilePic, enemyPic, floorPic, backgroundPic) <- loadAssets
    let initialGS = CGameState {
        player = createPlayer (0, 50),
        enemies = [createEnemy (-30, 50) EnemyA, createEnemy (30, 50) EnemyA],
        platforms = [] ++ createBigFloor (0, -150),
        portals =( Nothing, Nothing),
        level = Level1,
        projectiles = [],
        time = 0,
        picturess = [CPictureObject{picture = backgroundPic, name = "background"}, 
                     CPictureObject{picture = (scaleToObject playerPic (playerDataObject (createPlayer (0, 0)))), name = "player"} , 
                     CPictureObject{picture = (scaleToObject tilePic (platformNoDataObject (createPlatform (0,0)))), name = "tile"} , 
                     CPictureObject{picture = (scaleToObject floorPic (platformNoDataObject (createFloor (0,0)))), name = "floor"},
                     CPictureObject{picture = (scaleToObject enemyPic (enemyDataObject (createEnemy (0,0) EnemyA))), name = "enemy"}],
        deltaTime = 0,
        pressedKeys = []
    }
    play _display _color 120 initialGS screen eventHandler updater

loadAssets :: IO (Picture, Picture, Picture, Picture, Picture)
loadAssets = do
    backgroundPic <- loadBMP "images/background.bmp"
    playerPic <- loadBMP "images/mario.bmp"
    tilePic   <- loadBMP "images/tile.bmp"
    enemyPic  <- loadBMP "images/gumba.bmp"
    floorPic <- loadBMP "images/floor.bmp"
    return (playerPic, tilePic, enemyPic, floorPic, backgroundPic)

eventHandler :: Event -> GameState -> GameState
eventHandler (EventKey (Char c) Down _ _) gs =
  gs { pressedKeys = c : pressedKeys gs }
eventHandler (EventKey (Char c) Up _ _) gs =
  gs { pressedKeys = filter (/= c) (pressedKeys gs) }
eventHandler _ gs = gs

updater :: Float -> GameState -> GameState
updater dt gs = (updateState (updatePlayerSpeed gs) {time = time gs + dt, deltaTime = dt})

updatePlayerSpeed :: GameState -> GameState
updatePlayerSpeed gs = foldl updateSpeedChar gs (pressedKeys gs) 

updateSpeedChar :: GameState -> Char -> GameState
updateSpeedChar gs@(CGameState { player }) c =
  let pdo = playerDataObject player
  in case c of
       'w' | snd (dataObjectSpeed pdo) == 0 -> applySpeed _playerSpeedVertical
       'd' -> applySpeed _playerSpeedHorizontal
       'a' -> applySpeed (vectorMult _playerSpeedHorizontal (-1))
       _   -> gs
  where
    applySpeed delta =
      let p = player
          pdo = playerDataObject p
          newPDO = pdo { dataObjectSpeed = vectorAdd (dataObjectSpeed pdo) delta }
          newPlayer = p { playerDataObject = newPDO }
      in gs { player = newPlayer }

-- screen :: GameState -> Picture
-- screen gs = Pictures
--     [ getPicture "background" picturess'
--     , updatePicture (getPicture "player" picturess') (playerDataObject (player gs))
--     , Pictures (map (\x -> getPicturePlatform x picturess') (platforms gs))
--     , Pictures (map (\x -> getPictureEnemy x picturess') (enemies gs))
    
--     ]
--   where 
--     picturess' = picturess gs

screen :: GameState -> Picture
screen gs =
    let (mx, my) = dataObjectLocation (playerDataObject (player gs))
        camX = - mx
        camY = - my
    in translate camX camY $ Pictures
        [ getPicture "background" picturess'
        , updatePicture (getPicture "player" picturess') (playerDataObject (player gs))
        , Pictures (map (\x -> getPicturePlatform x picturess') (platforms gs))
        , Pictures (map (\x -> getPictureEnemy x picturess') (enemies gs))
        ]
  where
    picturess' = picturess gs


mergePictures :: [IO Picture] -> IO Picture
mergePictures list = do
    pic <- sequence list
    return (Pictures pic)

getPicture :: String -> [PictureObject] -> Picture
getPicture name pictures = picture (head (filter (\(CPictureObject picture picName) -> picName == name) pictures)) 

getPicturePlatform :: Platform -> [PictureObject] -> Picture
getPicturePlatform (CPlatformNormal object@(CDataObject _ _ _ (CHitbox shape _))) picturess 
 | getSize shape == (platformWidth, platformHeight) = updatePicture (getPicture "tile" picturess) (object)
 | getSize shape == (floorWidth, floorHeight) = updatePicture (getPicture "floor" picturess) (object)
 | otherwise = updatePicture (getPicture "tile" picturess) (object)
getPicturePlatform (CPlatformBreakable object _) picturess = updatePicture (getPicture "tile" picturess) (object)
 
getPictureEnemy :: Enemy -> [PictureObject] -> Picture
getPictureEnemy (CEnemy dataObject _ _) picturess = updatePicture (getPicture "enemy" picturess) (dataObject)