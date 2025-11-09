{-# language NamedFieldPuns #-}
{-
Vragen voor TA's
- Feedback over picture
- Feedback over typeclasses (geen gravity type)
-}

module Main where
import OurData
import Impure
    ( createEnemy,
      createFloor,
      createPlatform,
      createPlayer,
      floorHeight,
      floorWidth,
      getSize,
      platformHeight,
      platformWidth,
      scaleToObject,
      initialGameState )
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import Pure (addSpeed, updateState, updatePicture, vectorAdd, vectorMult)
import System.Random

_screenWidth = 800
_screenHeight = 400
_display = InWindow "Window" (_screenWidth, _screenHeight) (300, 300)
_color = makeColor 255 255 255 255  
_playerSpeed = 5
_playerSpeedHorizontal = (_playerSpeed, 0)
_playerSpeedVertical = (0, _playerSpeed * 50)

main :: IO ()
main = do
    backgroundPic <- loadBMP "images/background.bmp"
    playerPic     <- loadBMP "images/mario.bmp"
    tilePic       <- loadBMP "images/tile.bmp"
    enemyPic      <- loadBMP "images/gumba.bmp"
    floorPic      <- loadBMP "images/floor.bmp"
    gen <- newStdGen

    let pictures = [ CPictureObject { picture = backgroundPic, name = "background" }
           , CPictureObject { picture = scaleToObject (playerPic) (playerDataObject (createPlayer (0, 0))), name = "player" }
           , CPictureObject { picture = scaleToObject (tilePic) (platformNoDataObject (createPlatform (0, 0))), name = "tile" }
           , CPictureObject { picture = scaleToObject (floorPic) (platformNoDataObject (createFloor (0, 0))), name = "floor" }
           , CPictureObject { picture = scaleToObject (enemyPic) (enemyDataObject (createEnemy (0, 0) EnemyA)), name = "enemy" }
           ]

    let initialGS = (initialGameState gen) {picturess = pictures}
    play _display _color 30 initialGS screen eventHandler updater

pauseOverlay :: GameState -> [Picture]
pauseOverlay gs
  | paused gs = [Translate (-50) 0 $ Scale 0.3 0.3 $ Color red $ Text "PAUSED"]
  | otherwise = []

eventHandler :: Event -> GameState -> GameState
eventHandler (EventKey (SpecialKey KeySpace) Down _ _) gs = gs {paused = not (paused gs)}
eventHandler (EventKey (Char c) Down _ _) gs =
  gs { pressedKeys = c : pressedKeys gs }
eventHandler (EventKey (Char c) Up _ _) gs =
  gs { pressedKeys = filter (/= c) (pressedKeys gs) }
eventHandler _ gs = gs

updater :: Float -> GameState -> GameState
updater dt gs 
 | (paused gs) = gs
 | otherwise = (updateState (updatePlayerSpeed gs) {time = time gs + dt, deltaTime = dt})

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

screen :: GameState -> Picture
screen gs@CGameState{player = CPlayer{playerDataObject = CDataObject{dataObjectLocation = location}}} =
    let (mx, my) = dataObjectLocation (playerDataObject (player gs))
        camX = - mx
        camY = - my
    in translate camX camY $ Pictures
        [ Translate (fst location) (snd location) (getPicture "background" picturess')
        , updatePicture (getPicture "player" picturess') (playerDataObject (player gs))
        , Pictures (map (\x -> getPicturePlatform x picturess') (platforms gs))
        , Pictures (map (\x -> getPictureEnemy x picturess') (enemies gs))
        , Translate (fst location) (snd location) (Pictures (pauseOverlay gs))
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