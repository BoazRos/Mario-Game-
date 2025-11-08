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
import Pure (addSpeed, updateState)

_display = InWindow "Window" (800, 400) (300, 300)
_color = makeColor 255 255 255 255  
_initialGameState = initialGameState
_playerSpeed = 5


main :: IO ()
--main = do
-- gs <- (updater 0 _initialGameState)
-- print (player gs)
main = playIO _display _color 10 _initialGameState screen eventHandler updater

eventHandler :: Event -> GameState -> IO GameState
eventHandler (EventKey (Char d) Down _ _) gs = 
    let p = player gs 
        object = playerDataObject p        
        np = p{playerDataObject = addSpeed object (0, _playerSpeed)}
    in return gs{ player = np }
eventHandler _ gs = return gs;

updater :: Float -> GameState -> IO GameState
updater dt gs = return (updateState gs {time = time gs + dt})
--updater dt gs = return (updateState gs {player = (player gs){playerDataObject = (playerDataObject (player gs)){dataObjectSpeed = (_playerSpeed, 0)}} ,time = time gs + dt})

screen :: GameState -> IO Picture
screen gs = (picturess gs) 