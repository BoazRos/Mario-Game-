module OurData where 

import Graphics.Gloss

data GameState = CGameState {
    player :: Player,
    enemies :: [Enemy],
    platforms :: [Platform],
    portals :: (Portal, Portal),
    level :: Level,
    projectile :: [Projectile],
    time :: Time
} deriving (Show)

data Player = CPlayer {
    playerDataObject :: DataObject,
    playerLives :: Lives,
    footHitBox :: Hitbox
-- The hitbox of the foot of the player for jumping on enemies or to check if the player is grounded or not
} deriving (Show)

data Enemy = CEnemy {
    enemyDataObject :: DataObject,
    enemyType :: EnemyType, -- informs about behavior of the enemy
    enemyLives :: Lives,
    headHitBox :: Hitbox -- for detecting if the player has jumped on the enemy
} deriving (Show)

-- some platforms will crumble if the player jumps too many times on the platform, these platforms lose lives when jumped on, and crumble at zero lives
data Platform = CPlatformBreakable {
    platformBrDataObject :: DataObject,
    platformLives :: Lives
} | CPlatformNormal {
    platformNoDataObject :: DataObject
} deriving (Show)

-- There will be two portal types, between which you can teleport
data Portal = CPortal {
    portalDataObject :: DataObject,
    portalType :: PortalType
} deriving (Show)

data Level = Level1 | Level2 
 deriving (Eq, Show)

data Projectile = CProjectile {
    projectileDataObject :: DataObject,
    projectileType :: ProjectileType
} deriving (Show)

data DataObject = CDataObject {
    dataObjectLocation :: Point,
    dataObjectPicture :: Picture,
    dataObjectSpeed :: Speed,
    dataObjectMass :: Mass, -- the speed at which an object falls is based on its mass
    bodyHitBox :: Hitbox
} deriving (Show)

-- Speed is a point that represents a vector
type Speed = Point

type Mass = Float

data GroundStatus = Grounded | Afloat --is the object on a platform?
 deriving (Eq, Show)

newtype Time = CTime Float
 deriving (Eq, Show)

newtype Lives = CLives Int
 deriving (Eq, Show)

intToLives :: Int -> Lives
intToLives x 
 | x <= 0 = CLives 0 -- the amount of lives cannot be negative
 | otherwise = CLives x

data EnemyType = EnemyA | EnemyB 
 deriving (Eq, Show)

data ProjectileType = Portal | Bullet
 deriving (Eq, Show)

data PortalType = PortalA | PortalB
 deriving (Eq, Show)

data HitboxType = Physical | Ethereal -- Physical hitboxes collide with every pther object while Ethereal hitboxes can pass through other Ethereal objects
 deriving (Eq, Show)

data Hitbox = CHitbox Shape HitboxType
 deriving (Show)

data Shape = Circle Point Float | Rectangle Point Point
 deriving (Show)
-- Float = Radius and Point Point = bottom left, top right

-- Interval at which we update the physics
type Interval = Float

interval :: Interval
interval = 1

{-
class IsObject a where
 getPosition :: a -> Point
 move :: a -> Point -> a
 applyGravity :: a -> a
 isGrounded :: a -> GroundStatus
 getCollisions :: a -> [a]
-}