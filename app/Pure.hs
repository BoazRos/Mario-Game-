{-# language NamedFieldPuns #-}

module Pure where

import OurData
import Graphics.Gloss (Point, Picture(Translate))
import Impure (initialGameState)
import System.Random

-- Random gen for making a new random state, when the game is reset
gen = mkStdGen 1

updateState :: GameState -> GameState
updateState gs 
 | checkDeath gs = (initialGameState gen){picturess = (picturess gs)}
 | otherwise = gs{
  player      = updatePlayer      (player gs)       gs,
  enemies     = updateEnemies     (enemies gs)      gs,
  flag        = updateFlag        (flag gs)         gs }
 | otherwise = (initialGameState gen){picturess = (picturess gs)}


updatePlayer :: Player -> GameState -> Player
updatePlayer player@(CPlayer {playerDataObject = object}) gs
  = CPlayer {playerDataObject = updateDataObject object gs, 
             playerLives = fst (playerHit player gs),
             playerInvinTime = snd (playerHit player gs)}

-- Checks if the player is dead
checkDeath :: GameState -> Bool
checkDeath (CGameState {player = CPlayer {playerLives = lives, playerDataObject = object}}) =
  lives <= 0 || snd (dataObjectLocation object) < -300

-- Checks if the player has hit the flag
checkFlag :: GameState -> Bool
checkFlag (CGameState {player = CPlayer {playerDataObject = object}, flag})
  = collisionFlag object flag

updateEnemies :: [Enemy] -> GameState -> [Enemy]
updateEnemies es gs
  = filter enemyAliveCheck (map (\x -> updateEnemy (enemyBehave x gs) gs) es)

updateEnemy :: Enemy -> GameState -> Enemy
updateEnemy enemy@(CEnemy {enemyDataObject = object}) gs
  = enemy {enemyDataObject = updateDataObject object gs, enemyLives = enemyHit enemy gs}

-- Checks if an enemy is alive
enemyAliveCheck :: Enemy -> Bool
enemyAliveCheck CEnemy {enemyLives = CLives l} = l > 0

-- Applies behaviour of enemy to enemy based on enemy type
enemyBehave :: Enemy -> GameState -> Enemy
-- EnemyA just moves left
enemyBehave enemy@(CEnemy ob@(CDataObject {dataObjectSpeed = speed}) EnemyA _) gs
  = enemy {enemyDataObject = ob {dataObjectSpeed = moveLeft speed}}
    where moveLeft (x,y) = (-100, y)
-- enemyB jumps and moves left
enemyBehave enemy@(CEnemy ob@(CDataObject {dataObjectSpeed = speed}) EnemyB _) gs
  = enemy {enemyDataObject = ob {dataObjectSpeed = move speed}}
    where move (x, 0) = (-25, 200)
          move (x, y) = (-25, y)

-- check if the player has been hit by an enemy, and update their lives accordingly
-- additionaly, when hit the invinTime will be updated so the player gets time where they are immune to damage
-- if the player does not get hit, it returns the same lives and invinTime
playerHit :: Player -> GameState -> (Lives, Time)
playerHit player@(CPlayer {playerDataObject = object, playerLives = lives, playerInvinTime = iTime}) gameState@(CGameState {enemies, time})
  | any ouch collidedEnemies = (lives - (CLives 1), time + 1)
  | otherwise                = (lives, iTime)
    where ouch e          =  playerOuch player e gameState 
          collidedEnemies = collisionEnemies object enemies

-- check if an enemy has been hit by a player, and update their lives accordingly
enemyHit :: Enemy -> GameState -> Lives
enemyHit enemy@(CEnemy {enemyDataObject = object, enemyLives = lives}) gameState@(CGameState {player})
  | collidedPlayer == Nothing = lives  -- geen collision
  | otherwise                 = if playerJumpedOnEnemy player enemy
                                then lives - CLives 1  -- enemy krijgt damage
                                else lives              -- enemy blijft leven
  where collidedPlayer = collisionPlayer object player

playerJumpedOnEnemy :: Player -> Enemy -> Bool
playerJumpedOnEnemy pl en
  | playerFeetY > enemyHeadY - generosity = True   -- voeten van de speler boven het hoofd van de enemy
  | otherwise                 = False
  where
    playerFeetY = snd (feetObject (playerDataObject pl))
    enemyHeadY  = snd (headObject (enemyDataObject en))
    generosity = 10

--takes a player and an enemy that have collided, and returns True if the player should take damage,
--and False if the enemy should take damage
playerOuch :: Player -> Enemy -> GameState -> Bool
playerOuch pl en gs 
  | (time gs) < (playerInvinTime pl) = False
  | otherwise                        = playerFeetY < (ememyHeadY - generosity)
    where playerFeetY = snd (feetObject (playerDataObject pl))
          ememyHeadY  = snd (headObject (enemyDataObject en))
          -- the generosity can be increased to make it easier for the player to jump on an enemy
          -- and decreased to make it more difficult
          generosity = 20

-- Takes an object and returns the lowest point in its hitbox 
-- (for the rectangle the x is the middle of the hitbox)
-- check if an enemy has been hit by a player, and update their lives accordingly

feetObject :: DataObject -> Point
feetObject CDataObject {bodyHitBox = (CHitbox (Circle (x, y) r) _)}
  = (x, y - r)
feetObject CDataObject {bodyHitBox = (CHitbox (Rectangle (x1, y1) (x2, _)) _)}
  = ((x1 + x2)/2, y1)

-- Takes an object and returns the highest point in its hitbox 
-- (for the rectangle the x is the middle of the hitbox)
headObject :: DataObject -> Point
headObject CDataObject {bodyHitBox = (CHitbox (Circle (x, y) r) _)}
  = (x, y + r)
headObject CDataObject {bodyHitBox = (CHitbox (Rectangle (x1, _) (x2, y2)) _)}
  = ((x1 + x2)/2, y2)

vectorAdd :: Point -> Point -> Point
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

vectorMult  :: Point -> Float -> Point
vectorMult (x, y) n = (x*n, y*n)

updateFlag :: Flag -> GameState -> Flag
updateFlag flag@(CFlag {flagDataObject = object}) gs
  | checkFlag gs = flag {flagDataObject = object, reached = True}
  | otherwise = flag {flagDataObject = object}

updateDataObject :: DataObject -> GameState -> DataObject
updateDataObject object@(CDataObject 
  { dataObjectLocation  = location,
    dataObjectSpeed     = speed, 
    bodyHitBox          = hitbox
  })
  gameState
  = 
  object { 
    dataObjectLocation  = updateLocation object gameState,
    dataObjectSpeed     = updateSpeed object gameState,
    bodyHitBox          = updateHitbox object
              }
              
--helper function for updateDataObject
updateLocation :: DataObject -> GameState -> Point
updateLocation CDataObject {dataObjectLocation, dataObjectSpeed} CGameState {deltaTime}
  = vectorAdd dataObjectLocation (vectorMult dataObjectSpeed deltaTime)

-- UpdateSpeed  applies gravity and resistance
updateSpeed :: DataObject -> GameState -> Speed
updateSpeed object gs = dataObjectSpeed (checkBlockedPlatforms (applyGravity (applyResistance object gs) gs) gs)

-- Checks if an object is blocked by platforms, and updates speed accordingly
checkBlockedPlatforms :: DataObject -> GameState -> DataObject
checkBlockedPlatforms object@(CDataObject {dataObjectSpeed, dataObjectMass}) gs
  = foldr blocks object platformsHit
    where platformsHit = collisionPlatforms object (platforms gs)

-- The platform hits the object, so we return the object with the modified speed if the object is blocked
blocks :: Platform -> DataObject -> DataObject
-- if the platform is ethereal, the platform does not block the object
blocks CPlatformNormal {platformNoDataObject = CDataObject {bodyHitBox = CHitbox _ Ethereal}} object = object
-- if the platform is physical, then the object is blocked by the platform
blocks platform object | verticalBlock platform object = if rightBlock platform object then object {dataObjectSpeed = (min 0 xSpeed, ySpeed)}
                                                                                       else object {dataObjectSpeed = (max 0 xSpeed, ySpeed)}                               
                       | otherwise                     = if topBlock platform object   then object {dataObjectSpeed = (xSpeed, min 0 ySpeed)} 
                                                                                       else object {dataObjectSpeed = (xSpeed, max 0 ySpeed)}
  where (xSpeed, ySpeed) = dataObjectSpeed object

delta = 20
-- Returns True if the platfrom blocks the object's vertical movement
verticalBlock :: Platform -> DataObject -> Bool
-- normal platform, object with circular hitbox
verticalBlock CPlatformNormal {platformNoDataObject = pObject@(CDataObject {bodyHitBox = CHitbox (Rectangle (blX, blY) (trX, trY)) _})}
              object@(CDataObject {bodyHitBox = CHitbox (Circle (mX, mY) r) _})
  = not ((oY - r) + delta > trY || (oY + r) - delta < blY)
  where (pX, pY) = dataObjectLocation pObject
        (oX, oY) = dataObjectLocation object
-- breakable platform, object with circular hitbox
verticalBlock CPlatformBreakable {platformBrDataObject = pObject@(CDataObject {bodyHitBox = CHitbox (Rectangle (blX, blY) (trX, trY)) _})}
              object@(CDataObject {bodyHitBox = CHitbox (Circle (mX, mY) r) _})
  = not ((oY - r) + delta > trY || (oY + r) - delta < blY)
  where (pX, pY) = dataObjectLocation pObject
        (oX, oY) = dataObjectLocation object
-- circualr normal platform = error
verticalBlock CPlatformNormal {platformNoDataObject = pObject@(CDataObject {bodyHitBox = CHitbox (Circle _ _) _})}
              object
  = error "Platform hitbox is circular >:("
-- circualr breakable platform = error
verticalBlock CPlatformBreakable {platformBrDataObject = pObject@(CDataObject {bodyHitBox = CHitbox (Circle _ _) _})}
              object
  = error "Platform hitbox is circular >:("
-- normal platform, object with rectangular hitbox
verticalBlock CPlatformNormal {platformNoDataObject = pObject@(CDataObject {bodyHitBox = CHitbox (Rectangle (pblX, pblY) (ptrX, ptrY)) _})}
              object@(CDataObject {bodyHitBox = CHitbox (Rectangle (oblX, oblY) (otrX, otrY)) _})
  = not (oblY + delta > ptrY || otrY - delta < pblY)
-- breakable platform, object with rectangular hitbox
verticalBlock CPlatformBreakable {platformBrDataObject = pObject@(CDataObject {bodyHitBox = CHitbox (Rectangle (pblX, pblY) (ptrX, ptrY)) _})}
              object@(CDataObject {bodyHitBox = CHitbox (Rectangle (oblX, oblY) (otrX, otrY)) _})
  = not (oblY + delta > ptrY || otrY - delta < pblY)

-- Checks if the horizontal collsion between a platform and an object is caused by the platform being to the right of the object
rightBlock :: Platform -> DataObject -> Bool
rightBlock CPlatformNormal {platformNoDataObject = pObject} object
  = pX > oX
  where (pX, _) = dataObjectLocation pObject
        (oX, _) = dataObjectLocation object
rightBlock CPlatformBreakable {platformBrDataObject = pObject} object
  = pX > oX
  where (pX, _) = dataObjectLocation pObject
        (oX, _) = dataObjectLocation object

-- Checks if the vertical collsion between a platform and an object is caused by the platform being above the object
topBlock :: Platform -> DataObject -> Bool
topBlock CPlatformNormal {platformNoDataObject = pObject} object
  = pY > oY
  where (_, pY) = dataObjectLocation pObject
        (_, oY) = dataObjectLocation object
topBlock CPlatformBreakable {platformBrDataObject = pObject} object
  = pY > oY
  where (_, pY) = dataObjectLocation pObject
        (_, oY) = dataObjectLocation object

applyGravity :: DataObject -> GameState -> DataObject
applyGravity object@(CDataObject {dataObjectSpeed, dataObjectMass}) CGameState {deltaTime}
  = object {dataObjectSpeed = vectorAdd dataObjectSpeed gravityVec}
  where gravityVec = (0, -9.81 * deltaTime * dataObjectMass)

applyResistance :: DataObject -> GameState -> DataObject
applyResistance object@(CDataObject {dataObjectSpeed = (xSpeed, ySpeed)}) CGameState {deltaTime}
  = object { dataObjectSpeed = (xSpeed * dragFactor, ySpeed * dragFactor) }
  where
    dragFactor = 1 - c * deltaTime
    c = 0.5  -- resistance coefficient

addSpeed :: DataObject -> Speed -> DataObject
addSpeed object speed = object{dataObjectSpeed = vectorAdd (dataObjectSpeed object) speed} 

-- update the hitbox by making the middle of the hitbox the location 
updateHitbox :: DataObject -> Hitbox
updateHitbox CDataObject {bodyHitBox = CHitbox (Circle m r) t, dataObjectLocation = location}
  = CHitbox (Circle location r) t
updateHitbox CDataObject {bodyHitBox = CHitbox (Rectangle (x1, y1) (x2, y2)) t, dataObjectLocation = (xm, ym)}
  = CHitbox (Rectangle (xm - 0.5*hor, ym - 0.5*ver) (xm + 0.5*hor, ym + 0.5*ver)) t
  where hor = x2 - x1
        ver = y2 - y1

updatePicture :: Picture -> DataObject -> Picture
updatePicture pic object = (Translate (fst (dataObjectLocation object)) (snd (dataObjectLocation object)) pic)

-- Takes an object in a game state, and outputs Nothing if it does not collide with the player and Just the player if it does
collisionPlayer :: DataObject -> Player -> Maybe Player
collisionPlayer object p@(CPlayer {playerDataObject}) | objectHit object playerDataObject = Just p
                                                      | otherwise                         = Nothing

-- Filters the enemies based on if they collided with the object
collisionEnemies :: DataObject -> [Enemy] -> [Enemy]
collisionEnemies object es = filter (hitEnemy object) es
-- hitEnemy :: DataObject -> Enemy -> Bool
  where hitEnemy object CEnemy {enemyDataObject} = objectHit object enemyDataObject

-- Filters the platforms based on if they collided with the object
collisionPlatforms :: DataObject -> [Platform] -> [Platform]
collisionPlatforms object ps = filter (hitPlatform object) ps
-- hitPlatform :: DataObject -> Platform -> Bool
  where hitPlatform object CPlatformBreakable {platformBrDataObject}  = objectHit object platformBrDataObject
        hitPlatform object CPlatformNormal {platformNoDataObject}     = objectHit object platformNoDataObject

-- Takes an object in a game state, and outputs False if it does not collide with the flag and True if it does
collisionFlag :: DataObject -> Flag -> Bool
collisionFlag object (CFlag {flagDataObject}) = objectHit object flagDataObject

-- Takes two objects and checks if the collide
objectHit :: DataObject -> DataObject -> Bool
objectHit CDataObject {bodyHitBox = b1} CDataObject {bodyHitBox = b2}
  = collisionHit b1 b2

-- if one or both of the hitboxes are ethereal, there can never be a collision
-- if the hitboxes are the exact same, they are the same object and an object never collides with itself
collisionHit :: Hitbox -> Hitbox -> Bool
collisionHit b1 b2 | b1 == b2          = False
                   | otherwise         = collisionHit' b1 b2

collisionHit' :: Hitbox -> Hitbox -> Bool
collisionHit' (CHitbox (Circle p1 r1) _) (CHitbox (Circle p2 r2) _) = ((distance p1 p2) - (r1 + r2)) < 0
collisionHit' (CHitbox (Circle (cx, cy) r) _) (CHitbox (Rectangle (x1, y1) (x2, y2)) _) = 
 let 
  xmin = min x1 x2
  xmax = max x1 x2
  ymin = min y1 y2
  ymax = max y1 y2
  -- dichtstbijzijnde punt op de rechthoek t.o.v. cirkelcentrum
  closestX = clamp cx xmin xmax
  closestY = clamp cy ymin ymax
  -- afstand van cirkelcentrum tot dat punt
  dist2 = distance (cx, cy) (closestX, closestY)
 in dist2 <= r ^ 2
collisionHit' (CHitbox (Rectangle (x1a, y1a) (x2a, y2a)) _) (CHitbox (Rectangle (x1b, y1b) (x2b, y2b)) _) = 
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
distance (x1, y1) (x2, y2) =
  sqrt ((x2 - x1)^2 + (y2 - y1)^2)

clamp :: Ord a => a -> a -> a -> a
clamp v lo hi = max lo (min hi v)