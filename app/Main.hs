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
import Pure
import System.Random

_screenWidth = 800
_screenHeight = 400
_display = InWindow "Window" (_screenWidth, _screenHeight) (300, 300)
_color = makeColor 255 255 255 255  
_playerSpeed = 5
_playerSpeedHorizontal = (_playerSpeed, 0)
_playerSpeedVertical = (0, _playerSpeed * 50)
_begintext = "Thank for playing our Mario game. We hope you enjoy! \nCONTROLS:\nW:     Jump\nA:     Move left\nD:     Move right\nSPACE: Pauses the game\nR:     Resets the game\nESC:   Closes the game"

main :: IO ()
main = do
    backgroundPic <- loadBMP "images/background.bmp"
    playerPic     <- loadBMP "images/mario.bmp"
    
    
    tilePic       <- loadBMP "images/tile.bmp"
    enemyPic      <- loadBMP "images/gumba.bmp"
    floorPic      <- loadBMP "images/floor.bmp"
    flagPic       <- loadBMP "images/flag.bmp"
    gen           <- newStdGen

    playerPic1    <- loadBMP "images/default dance/d1.bmp"
    playerPic2    <- loadBMP "images/default dance/d2.bmp"
    playerPic3    <- loadBMP "images/default dance/d3.bmp"
    playerPic4    <- loadBMP "images/default dance/d4.bmp"
    playerPic5    <- loadBMP "images/default dance/d5.bmp"
    playerPic6    <- loadBMP "images/default dance/d6.bmp"
    playerPic7    <- loadBMP "images/default dance/d7.bmp"
    playerPic8    <- loadBMP "images/default dance/d8.bmp"
    playerPic9    <- loadBMP "images/default dance/d9.bmp"
    playerPic10    <- loadBMP "images/default dance/d10.bmp"
    playerPic11    <- loadBMP "images/default dance/d11.bmp"
    playerPic12    <- loadBMP "images/default dance/d12.bmp"
    playerPic13    <- loadBMP "images/default dance/d13.bmp"

    let pictures = [ CPictureObject { picture = backgroundPic, name = "background" }
<<<<<<< HEAD
           , CPictureObject { picture = scaleToObject (playerPic) (playerDataObject (createPlayer (0, 0))), name = "player" }
           , CPictureObject { picture = scaleToObject (tilePic) (platformNoDataObject (createPlatform (0, 0))), name = "tile" }
           , CPictureObject { picture = scaleToObject (floorPic) (platformNoDataObject (createFloor (0, 0))), name = "floor" }
           , CPictureObject { picture = scaleToObject (enemyPic) (enemyDataObject (createEnemy (0, 0) EnemyA)), name = "enemy" }
           , CPictureObject { picture = scaleToObject (flagPic) (flagDataObject (createFlag (0, 0))), name = "flag"}
           , CPictureObject { picture = scaleToObject (playerPic1) (playerDataObject (createPlayer (0, 0))), name = "player1" }
           , CPictureObject { picture = scaleToObject (playerPic2) (playerDataObject (createPlayer (0, 0))), name = "player2" }
           , CPictureObject { picture = scaleToObject (playerPic3) (playerDataObject (createPlayer (0, 0))), name = "player3" }
           , CPictureObject { picture = scaleToObject (playerPic4) (playerDataObject (createPlayer (0, 0))), name = "player4" }
           , CPictureObject { picture = scaleToObject (playerPic5) (playerDataObject (createPlayer (0, 0))), name = "player5" }
           , CPictureObject { picture = scaleToObject (playerPic6) (playerDataObject (createPlayer (0, 0))), name = "player6" }
           , CPictureObject { picture = scaleToObject (playerPic7) (playerDataObject (createPlayer (0, 0))), name = "player7" }
           , CPictureObject { picture = scaleToObject (playerPic8) (playerDataObject (createPlayer (0, 0))), name = "player8" }
           , CPictureObject { picture = scaleToObject (playerPic9) (playerDataObject (createPlayer (0, 0))), name = "player9" }
           , CPictureObject { picture = scaleToObject (playerPic10) (playerDataObject (createPlayer (0, 0))), name = "player10" }
           , CPictureObject { picture = scaleToObject (playerPic11) (playerDataObject (createPlayer (0, 0))), name = "player11" }
           , CPictureObject { picture = scaleToObject (playerPic12) (playerDataObject (createPlayer (0, 0))), name = "player12" }
           , CPictureObject { picture = scaleToObject (playerPic13) (playerDataObject (createPlayer (0, 0))), name = "player13" }
=======
           , CPictureObject { picture = scaleToObject (playerPic) (playerDataObject     (createPlayer   (0, 0))),         name = "player" }
           , CPictureObject { picture = scaleToObject (tilePic)   (platformNoDataObject (createPlatform (0, 0))),         name = "tile" }
           , CPictureObject { picture = scaleToObject (floorPic)  (platformNoDataObject (createFloor    (0, 0))),         name = "floor" }
           , CPictureObject { picture = scaleToObject (enemyPic)  (enemyDataObject      (createEnemy    (0, 0) EnemyA)),  name = "enemy" }
           , CPictureObject { picture = scaleToObject (flagPic)   (flagDataObject       (createFlag     (0, 0))),         name = "flag"}
>>>>>>> eb3dbfe27befd9b7c3c0a0974f45c9023dbe309b
           ]

    writeFile "enjoy.txt" _begintext 
    let initialGS = (initialGameState gen) {picturess = pictures}
    play _display _color 60 initialGS screen eventHandler updater

pauseOverlay :: GameState -> [Picture]
pauseOverlay gs
  | paused gs = [Scale 0.3 0.3 $ Color red $ Text "PAUSED"]
  | otherwise = []

winOverlay :: GameState -> [Picture]
winOverlay CGameState{flag = CFlag{reached = r}}
 | r = [Scale 0.3 0.3 $ Color red $ Text "You Won! \n press 'r' to reset"]
 | otherwise = []

eventHandler :: Event -> GameState -> GameState
eventHandler (EventKey (SpecialKey KeySpace) Down _ _) gs
  = gs {paused = not (paused gs)}
eventHandler (EventKey (Char 'r') Down _ _) gs 
  = (initialGameState gen){picturess = (picturess gs)}
eventHandler (EventKey (Char c) Down _ _) gs
  = gs { pressedKeys = c : pressedKeys gs }
eventHandler (EventKey (Char c) Up _ _) gs
 = gs { pressedKeys = filter (/= c) (pressedKeys gs) }
eventHandler _ gs 
  = gs

updater :: Float -> GameState -> GameState
updater dt gs@CGameState{flag = CFlag{reached = r}}
 | paused gs = gs
 | otherwise = updateState (updatePlayerSpeed gs) {time = time gs + dt, deltaTime = dt}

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
      let p         = player
          pdo       = playerDataObject p
          newPDO    = pdo { dataObjectSpeed = Impure.vectorAdd (dataObjectSpeed pdo) delta }
          newPlayer = p { playerDataObject = newPDO }
      in gs { player = newPlayer }

screen :: GameState -> Picture
screen gs@CGameState{player = CPlayer{playerDataObject = CDataObject{dataObjectLocation = location}}, flag = CFlag{flagDataObject = CDataObject{dataObjectLocation = flagLocation}}} =
    let (mx, my) = dataObjectLocation (playerDataObject (player gs))
        camX = - mx
        camY = - my
    in translate camX camY $ Pictures
        [ Translate (fst location) (snd location) (getPicture "background" picturess')
        , updatePicture (getPicture (getPlayerPictureName gs) picturess') (playerDataObject (player gs))
        , Pictures (map (\x -> getPicturePlatform x picturess') (platforms gs))
        , Pictures (map (\x -> getPictureEnemy x picturess') (enemies gs))
        , Translate (fst location) (snd location) (Pictures (pauseOverlay gs))
        , Translate (fst location - 300) (snd location) (Pictures (winOverlay gs)) 
        , Translate (fst flagLocation) (snd flagLocation) (getPicture "flag" picturess')
        ]
  where
    picturess' = picturess gs

getPlayerPictureName :: GameState -> String
getPlayerPictureName CGameState{time = t, flag = CFlag{reached = r}} 
 | r = "player" ++ (show (1 + ((round t * 4) `mod` 14)))
 | otherwise = "player"
 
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