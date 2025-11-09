{-# language NamedFieldPuns #-}

module Pure where

import OurData
import Graphics.Gloss (Point, Picture(Translate))
import Impure (initialGameState)

-- Interval at which we update the physics
type Interval = Float

interval :: Interval
interval = 1

updateState :: GameState -> GameState
updateState gs 
 | checkDeath gs = initialGameState{picturess = (picturess gs)}
 | otherwise = gs{
  player      = updatePlayer      (player gs)       gs,
  enemies     = updateEnemies     (enemies gs)      gs,
  platforms   = updatePlatforms   (platforms gs)    gs,
  portals     = updatePortals     (portals gs)      gs,
  projectiles = updateProjectiles (projectiles gs)  gs,
  flag        = updateFlag        (flag gs)         gs }

--helper functions for updateState
updatePlayer :: Player -> GameState -> Player
updatePlayer player@(CPlayer {playerDataObject = object}) gameState
  = CPlayer {playerDataObject = updateDataObject object gameState, playerLives = fst (playerHit player gameState), playerInvinTime = snd (playerHit player gameState)}

-- Checks if the player is dead
checkDeath :: GameState -> Bool
checkDeath (CGameState {player = CPlayer {playerLives = lives, playerDataObject = object}}) =
  lives <= 0 || snd (dataObjectLocation object) < -300

-- Checks if the player has hit the flag
checkFlag :: GameState -> Bool
checkFlag (CGameState {player = CPlayer {playerDataObject = object}, flag})
  = collisionFlag object flag

updateEnemies :: [Enemy] -> GameState -> [Enemy]
updateEnemies es gameState = filter enemyAliveCheck (map (\x -> updateEnemy (enemyBehave x gameState) gameState) es)

--helper function for updataEnemies
updateEnemy :: Enemy -> GameState -> Enemy
updateEnemy enemy@(CEnemy {enemyDataObject = object, enemyType}) gameState
  = CEnemy {enemyDataObject = updateDataObject object gameState, enemyType, enemyLives = enemyHit enemy gameState}

-- Checks if an enemy is alive
enemyAliveCheck :: Enemy -> Bool
enemyAliveCheck CEnemy {enemyLives = CLives l} = l > 0

-- Applies behaviour of enemy to enemy based on enemy type
enemyBehave :: Enemy -> GameState -> Enemy
enemyBehave enemy@(CEnemy ob@(CDataObject {dataObjectSpeed = speed}) EnemyA _) gs
  = enemy {enemyDataObject = ob {dataObjectSpeed = moveLeft speed}}
    where moveLeft (x,y) = (-25, y)
-- enemyB is the same as enemyA for now
enemyBehave enemy@(CEnemy ob@(CDataObject {dataObjectSpeed = speed}) EnemyB _) gs
  = enemy {enemyDataObject = ob {dataObjectSpeed = moveLeft speed}}
    where moveLeft (x,y) = (-25, y)

-- check if the player has been hit by an enemy, and update their lives accordingly
-- additionaly, when hit the invinTime will be update so the player gets time where they are immune to damage
-- if the player does not get hit, it returns the same lives and invinTime
playerHit :: Player -> GameState -> (Lives, Time)
playerHit player@(CPlayer {playerDataObject = object, playerLives = lives, playerInvinTime = iTime}) gameState@(CGameState {enemies, time})
  | any ouch collidedEnemies = (lives - (CLives 1), time + 1)
  | otherwise                = (lives, iTime)
    where ouch e          =  playerOuch player e gameState 
          collidedEnemies = collisionEnemies object enemies

-- checks if the player has been hit by a bullet, and update their lives accordingly
playerShot :: Player -> GameState -> Lives
playerShot player@(CPlayer {playerDataObject = CDataObject {bodyHitBox = CHitbox _ plHbType}, playerLives = lives}) gameState@(CGameState {projectiles})
  = foldr bulletHit lives (onlyBullets projectiles)
  -- BulletHit :: Projectile -> Lives -> Lives
    where bulletHit pr@(CProjectile {projectileDataObject = CDataObject {bodyHitBox = CHitbox _ prHbType}}) li | plHbType /= Ethereal && 
                                                                                                                 prHbType /= Ethereal &&
                                                                                                                 collisionPlayer (projectileDataObject pr) player == Just player
                                                                                                                  = li - (CLives 1)
                                                                                                               | otherwise
                                                                                                                  = li 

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

updatePlatforms :: [Platform] -> GameState -> [Platform]
updatePlatforms ps gs = map (\x -> updatePlatform x gs) ps

updatePlatform :: Platform -> GameState -> Platform
updatePlatform p gs = p

updatePortals :: (Maybe Portal, Maybe Portal) -> GameState -> (Maybe Portal, Maybe Portal)
updatePortals portals gameState = addPortals newPs portals
  where newPs = newPortals (projectiles gameState) gameState

addPortals :: [Maybe Portal] -> (Maybe Portal, Maybe Portal) -> (Maybe Portal, Maybe Portal)
addPortals newPs oldPs = foldr addPortal oldPs newPs

addPortal :: Maybe Portal -> (Maybe Portal, Maybe Portal) -> (Maybe Portal, Maybe Portal)
addPortal newP (oldP, olderP) = (newP, oldP)

vectorAdd :: Point -> Point -> Point
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

vectorMult  :: Point -> Float -> Point
vectorMult (x, y) n = (x*n, y*n)

-- Updating individual portals seems unnecessary, therefore this function is never called
updatePortal :: Maybe Portal -> GameState -> Maybe Portal
updatePortal Nothing gameState = Nothing                              
updatePortal (Just (CPortal {portalDataObject = object})) gameState
  = Just (CPortal {portalDataObject = updateDataObject object gameState})

-- Takes a list of all projectiles and the gamestate and returns a list of Just the new portals
-- We remove all Nothings from the returned list and we remove all bullets from the projectile input list
newPortals :: [Projectile] -> GameState -> [Maybe Portal]
newPortals projectiles gameState = filter (/= Nothing) (map f (onlyPProjectile projectiles))
  where f projectile@(CProjectile {projectileDataObject = CDataObject {dataObjectLocation}})
          | checkProjectileBlock projectile gameState = Just (makePortal dataObjectLocation)
          | otherwise                                 = Nothing

-- Takes a list of projectiles and returns only the portal projectiles
onlyPProjectile :: [Projectile] -> [Projectile]
onlyPProjectile ps = filter isPortal ps
  where isPortal CProjectile {projectileType = Portal} = True
        isPortal CProjectile {projectileType = Bullet} = False

-- Takes a list of projectiles and returns only the bullets
onlyBullets :: [Projectile] -> [Projectile]
onlyBullets ps = filter isBullet ps
  where isBullet CProjectile {projectileType = Bullet} = True
        isBullet CProjectile {projectileType = Portal} = False

-- Makes a portal at the given point
makePortal :: Point -> Portal
makePortal p = CPortal {portalDataObject = CDataObject {dataObjectLocation = p, dataObjectSpeed = (0,0), dataObjectMass = 0, bodyHitBox = (CHitbox (Circle p 10) Ethereal)}}

chooseLevel :: Level -> GameState
chooseLevel = undefined

updateProjectiles :: [Projectile] -> GameState -> [Projectile]
updateProjectiles ps gameState
  = filter (\x -> not (checkProjectileBlock x gameState)) (map (\x -> updateProjectile x gameState) ps)

--helper function for updateProjectiles
-- Projectile updated upon collision not yet added
updateProjectile :: Projectile -> GameState -> Projectile
updateProjectile CProjectile {projectileDataObject = object, projectileType} gameState
  = CProjectile {projectileDataObject = updateDataObject object gameState, projectileType}

-- Returns True if the projectile blocked by certain physical objects
checkProjectileBlock :: Projectile -> GameState -> Bool
checkProjectileBlock (CProjectile object Portal) CGameState {enemies, platforms}
  = (collisionEnemies object enemies /= []) && (collisionPlatforms object platforms /= [])
checkProjectileBlock (CProjectile object Bullet) CGameState {player, platforms}
  = (collisionPlayer object player /= Nothing) && (collisionPlatforms object platforms /= [])

updateFlag :: Flag -> GameState -> Flag
updateFlag flag@(CFlag {flagDataObject = object}) gs
  | checkFlag gs = flag {flagDataObject = object, reached = True}
  | otherwise = flag {flagDataObject = object}

updateTime :: Time -> Time
updateTime = undefined

updateDataObject :: DataObject -> GameState -> DataObject
updateDataObject object@(CDataObject 
  { dataObjectLocation  = location,
    dataObjectSpeed     = speed,
    dataObjectMass      = mass, 
    bodyHitBox          = hitbox
  })
  gameState
  = 
  CDataObject { 
    dataObjectLocation  = updateLocation object gameState,
    dataObjectSpeed     = updateSpeed object gameState,
    dataObjectMass      = updateMass object gameState, 
    bodyHitBox          = updateHitbox object
              }
              
--helper function for updateDataObject
updateLocation :: DataObject -> GameState -> Point
updateLocation CDataObject {dataObjectLocation, dataObjectSpeed} CGameState {deltaTime}
  = vectorAdd dataObjectLocation (vectorMult dataObjectSpeed deltaTime)

-- For now, updateSpeed just applies gravity and resistance, but it should also change based on player input
updateSpeed :: DataObject -> GameState -> Speed
updateSpeed object gameState = dataObjectSpeed (checkBlockedPlatforms (applyGravity (applyResistance object gameState) gameState) gameState)

-- Checks if an object is blocked by platforms, and updates speed accordingly
checkBlockedPlatforms :: DataObject -> GameState -> DataObject
checkBlockedPlatforms object@(CDataObject {dataObjectSpeed, dataObjectMass}) gameState
  = foldr blocks object platformsHit
    where platformsHit = collisionPlatforms object (platforms gameState)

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

-- For now, updateMass just returns the mass
updateMass :: DataObject -> GameState -> Mass
updateMass CDataObject {dataObjectMass} _
  = dataObjectMass  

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

normalVector :: DataObject -> DataObject -> Point
normalVector = undefined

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

-- Filters the portals based on if they collided with the object
collisionPortals :: DataObject -> (Maybe Portal, Maybe Portal) -> [Portal]
collisionPortals object ps = filter (hitPortal object) (psToList ps)
--hitPortal :: DataObject -> Portal -> Bool
  where hitPortal object CPortal {portalDataObject} = objectHit object portalDataObject
        psToList (Nothing, Nothing) = []
        psToList (Just p1, Nothing) = [p1]
        psToList (Nothing, Just p2) = [p2]
        psToList (Just p1, Just p2) = [p1, p2]

-- Filters the projectiles based on if they collided with the object
collisionProjectiles :: DataObject -> [Projectile] -> [Projectile]
collisionProjectiles object ps = filter (hitProjectile object) ps
-- hitProjectile :: DataObject -> Projectile -> Bool
  where hitProjectile object CProjectile {projectileDataObject} = objectHit object projectileDataObject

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