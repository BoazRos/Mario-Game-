module OurData where 

import Graphics.Gloss

--data State a = State a 
--picturess instead of pictures!
data GameState = CGameState {
    player      :: Player,
    enemies     :: [Enemy],
    platforms   :: [Platform],
    portals     :: (Maybe Portal, Maybe Portal),
    level       :: Level,
    projectiles :: [Projectile],
    time        :: Time,
    picturess   :: [PictureObject],
    deltaTime   :: Time,
    pressedKeys :: [Char],
    paused      :: Bool,
    flag        :: Flag
}

data Player = CPlayer {
    playerDataObject    :: DataObject,
    playerLives         :: Lives,
    playerInvinTime     :: Time
} deriving (Show, Eq)

data Enemy = CEnemy {
    enemyDataObject :: DataObject,
    enemyType       :: EnemyType, -- informs about behavior of the enemy
    enemyLives      :: Lives
} deriving (Show, Eq)

-- some platforms will crumble if the player jumps too many times on the platform, these platforms lose lives when jumped on, and crumble at zero lives
data Platform = CPlatformBreakable {
    platformBrDataObject    :: DataObject,
    platformLives           :: Lives
} | CPlatformNormal {
    platformNoDataObject    :: DataObject
} deriving (Show, Eq)

-- There will be two portal types, between which you can teleport
data Portal = CPortal {
    portalDataObject    :: DataObject
} deriving (Eq, Show)

data Level = Level1 | Level2 
 deriving (Eq, Show)

data Projectile = CProjectile {
    projectileDataObject    :: DataObject,
    projectileType          :: ProjectileType
} deriving (Show)

data DataObject = CDataObject {
    dataObjectLocation  :: Point,
    dataObjectSpeed     :: Speed,
    dataObjectMass      :: Mass, -- the speed at which an object falls is based on its mass
    bodyHitBox          :: Hitbox
} deriving (Show, Eq)

data PictureObject = CPictureObject{
    picture :: Picture,
    name :: String
}

data Flag = CFlag {
    flagDataObject :: DataObject,
    reached :: Bool
}

-- Speed is a point that represents a vector
type Speed = Point
type Mass = Float
type Time = Float

data GroundStatus = Grounded | Afloat --is the object on a platform?
 deriving (Eq, Show)


newtype Lives = CLives Int
 deriving (Eq, Show, Ord)

-- instance Ord Lives where
--  compare (CLives a) (CLives b) = compare a b

instance Num Lives where
    (CLives i1) - (CLives i2) | (i1 - i2) >= 0 = CLives (i1 - i2)
                              | otherwise      = CLives 0 -- the amount of lives cannot be negative   
    fromInteger i           = CLives (fromInteger i)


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
 deriving (Eq, Show)

data Shape = Circle Point Float | Rectangle Point Point
 deriving (Eq, Show)
-- Float = Radius and Point Point = bottom left, top right

{-
class IsObject a where
 getPosition :: a -> Point
 move :: a -> Point -> a
 applyGravity :: a -> a
 isGrounded :: a -> GroundStatus
 getCollisions :: a -> [a]
-}