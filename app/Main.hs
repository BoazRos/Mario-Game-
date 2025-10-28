{-
Vragen voor TA's
- Feedback over picture
- Feedback over typeclasses (geen gravity type)
-}

module Main where

import Graphics.Gloss

main :: IO ()
main = display
 (InWindow "Mijn Eerste Screen" (800, 600) (100, 100))  -- venstertitel, grootte, positie
  white 
 (Circle 80)