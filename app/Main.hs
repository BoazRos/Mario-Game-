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
import Pure (addSpeed, updateState, updatePicture)

_display = InWindow "Window" (800, 400) (300, 300)
_color = makeColor 255 255 255 255  
_initialGameState = initialGameState
_playerSpeed = 5


main :: IO ()
--main = do
-- gs <- (updater 0 _initialGameState)
-- print (player gs)
main = playIO _display _color 20 _initialGameState screen eventHandler updater

eventHandler :: Event -> GameState -> IO GameState
eventHandler (EventKey (Char d) Down _ _) gs = 
    let p = player gs 
        object = playerDataObject p        
        np = p{playerDataObject = addSpeed object (_playerSpeed, 0)}
    in return gs{ player = np }
eventHandler _ gs = return gs;

updater :: Float -> GameState -> IO GameState
updater dt gs = return (updateState gs {time = time gs + dt})
--updater dt gs = return (updateState gs {player = (player gs){playerDataObject = (playerDataObject (player gs)){dataObjectSpeed = (_playerSpeed, 0)}} ,time = time gs + dt})

-- screen :: GameState -> IO Picture
-- screen gs = do 
--     pi <- sequence (map (\(CPictureObject picture _) -> picture) (picturess gs))
--     return (Pictures pi)

screen :: GameState -> IO Picture
screen (CGameState player enemies platforms portals _ projectiles _ picturess) = 
    mergePictures [updatePicture (getPicture "player" picturess) (playerDataObject player), 
    mergePictures (map (\x -> getPicturePlatform x  picturess) platforms)
    ]

mergePictures :: [IO Picture] -> IO Picture
mergePictures list = do
    pic <- sequence list
    return (Pictures pic)

getPicture :: String -> [PictureObject] -> IO Picture
getPicture name pictures = picture (head (filter (\(CPictureObject picture picName) -> picName == name) pictures)) 

getPicturePlatform :: Platform -> [PictureObject] -> IO Picture
getPicturePlatform (CPlatformNormal dataObject) picturess = updatePicture (getPicture "tile" picturess) (dataObject)
getPicturePlatform (CPlatformBreakable dataObject _) picturess = updatePicture (getPicture "tile" picturess) (dataObject)
