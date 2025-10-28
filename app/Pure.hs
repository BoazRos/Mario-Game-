module Pure where

import Control.Monad.State

updateState :: State GameState -> State GameState
updateState = undefined

--helper functions for updateState
updatePlayer :: Player -> Player
updatePlayer = undefined

updateEnemies :: [Enemy] -> [Enemy]
updateEnemies = undefined

updatePortals :: (Portal, Portal) -> (Portal, Portal)
updatePortals = undefined

updateLevel :: Level -> Level
updateLevel = undefined

updateProjectiles :: [Projectile] -> [Projectile]
updateProjectiles = undefined

updateTime :: Time -> Time
updateTime = undefined

updateDataObject :: DataObject -> DataObject
updateDataObject = undefined

--helper functions for updateDataObject
updateLocation :: DataObject -> GameState -> DataObject
updateLocation DataObject {dataObjectLocation = location, dataObjectSpeed = speed}

applyGravity :: DataObject -> GameState -> Vector
applyGravity DataObject {dataObjectLocation = location, dataObjectSpeed = speed, dataObjectMass = mass}
    = undefined

--vectorAddition :: Point -> Point -> Vector Float
--vectorAddition v1 v2 = V.zipWith (+) v1 v2

updateSpeed :: DataObject -> GameState -> DataObject
updateSpeed = undefined

updateMass :: DataObject -> GameState -> DataObject
updateMass = undefind

-- Takes an object in a game state, and outputs the list of all objects it collides with and its normal vector
checkCollision :: DataObject -> [DataObject] -> [(DataObject, Vector)]
checkCollision = undefined
--checkCollision Do [] = []
--checkCollision Do (d:ds) 
-- | checkCollision

collisionHit :: Hitbox -> Hitbox -> Bool
collisionHit (Circle p1 r1) (Circle p2 r2) = if ((distance p1 p2) - (r1 + r2)) < 0 then true else false
collisionHit (Circle (Point c1 c2) r) (Rectangle (Point x1 y1) (Point x2 y2)) = 
 let 
  xmin = min x1 x2
  xmax = max x1 x2
  ymin = min y1 y2
  ymax = max y1 y2
  -- dichtstbijzijnde punt op de rechthoek t.o.v. cirkelcentrum
  closestX = clamp cx xmin xmax
  closestY = clamp cy ymin ymax
  -- afstand van cirkelcentrum tot dat punt
  dist2 = distance (Point cx cy) (Point closestX closestY)
 in dist2 <= r ^ 2
collisionHit (Rectangle (Point ax1 ay1) (Point ax2 ay2)) (Rectangle (Point bx1 by1) (Point bx2 by2)) = 
 let 
  axMin = min x1a x2a
  axMax = max x1a x2a
  ayMin = min y1a y2a
  ayMax = max y1a y2a

  bxMin = min x1b x2b
  bxMax = max x1b x2b
  byMin = min y1b y2b
  byMax = max y1b y2b
 in axMax >= bxMin && bxMax >= axMin &&
   ayMax >= byMin && byMax >= ayMin

distance :: Point -> Point -> Float
distance (Point x1 y1) (Point x2 y2) =
  sqrt ((x2 - x1)^2 + (y2 - y1)^2)

clamp :: Ord a => a -> a -> a -> a
 clamp v lo hi = max lo (min hi v)