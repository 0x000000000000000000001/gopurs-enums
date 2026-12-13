module Test.Data.Enum (testEnum) where

import Prelude

import Data.Enum (class BoundedEnum, class Enum, Cardinality, defaultCardinality, defaultFromEnum, defaultToEnum, downFrom, downFromIncluding, enumFromThenTo, enumFromTo, fromEnum, pred, succ, toEnum, toEnumWithDefaults, upFrom, upFromIncluding)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.NonEmpty ((:|))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assertEqual)

data T = A | B | C | D | E

derive instance eqT  :: Eq  T
derive instance ordT :: Ord T

instance showT :: Show T where
  show = case _ of
    A -> "A"
    B -> "B"
    C -> "C"
    D -> "D"
    E -> "E"

instance enumT :: Enum T where
  succ A = Just B
  succ B = Just C
  succ C = Just D
  succ D = Just E
  succ E = Nothing

  pred A = Nothing
  pred B = Just A
  pred C = Just B
  pred D = Just C
  pred E = Just D

instance boundedT :: Bounded T where
  bottom = A
  top = E

instance boundedEnumT :: BoundedEnum T where
  cardinality = defaultCardinality
  toEnum = defaultToEnum
  fromEnum = defaultFromEnum

-- | A newtype over Int which is supposed to represent Ints bounded between 0
-- | and 100,000. Why 100,000? It seems to be large enough that we are very
-- | likely to see stack overflow errors if we've managed to break TCO.
newtype Upto100k = Upto100k Int

derive newtype instance eqUpto100k :: Eq Upto100k
derive newtype instance ordUpto100k :: Ord Upto100k
derive newtype instance showUpto100k :: Show Upto100k

instance boundedUpto100k :: Bounded Upto100k where
  top = Upto100k 100000
  bottom = Upto100k 0

instance enumUpto100k :: Enum Upto100k where
  succ (Upto100k x) = if (x+1) > 100000 then Nothing else Just (Upto100k (x+1))
  pred (Upto100k x) = if (x-1) < 0 then Nothing else Just (Upto100k (x-1))

instance boundedEnumUpto100k :: BoundedEnum Upto100k where
  cardinality = defaultCardinality
  toEnum = defaultToEnum
  fromEnum = defaultFromEnum

testEnum :: Effect Unit
testEnum = do
  log "enumFromTo"
  assertEqual
    { actual: enumFromTo A A
    , expected: [A]
    }
  assertEqual
    { actual: enumFromTo B A
    , expected: [B, A]
    }
  assertEqual
    { actual: enumFromTo A C
    , expected: [A, B, C]
    }
  assertEqual
    { actual: enumFromTo A E
    , expected: [A, B, C, D, E]
    }
  assertEqual
    { actual: enumFromTo 0 3
    , expected: [0, 1, 2, 3]
    }
  assertEqual
    { actual: enumFromTo 'c' 'a'
    , expected: ['c', 'b', 'a']
    }

  log "enumFromThenTo"
  assertEqual
    { actual: enumFromThenTo A B E
    , expected: [A, B, C, D, E]
    }
  assertEqual
    { actual: enumFromThenTo A C E
    , expected: [A, C, E]
    }
  assertEqual
    { actual: enumFromThenTo A E E
    , expected: [A, E]
    }
  assertEqual
    { actual: enumFromThenTo A C C
    , expected: [A, C]
    }
  assertEqual
    { actual: enumFromThenTo A C D
    , expected: [A, C]
    }

  log "upFrom"
  assertEqual
    { actual: upFrom B
    , expected: [C, D, E]
    }
  assertEqual
    { actual: upFrom D
    , expected: [E]
    }
  assertEqual
    { actual: upFrom E
    , expected: []
    }

  log "upFromIncluding"
  assertEqual
    { actual: upFromIncluding B
    , expected: [B, C, D, E]
    }
  assertEqual
    { actual: upFromIncluding B
    , expected: B :| [C, D, E]
    }
  assertEqual
    { actual: upFromIncluding D
    , expected: D :| [E]
    }
  assertEqual
    { actual: upFromIncluding E
    , expected: E :| []
    }

  log "downFrom"
  assertEqual
    { actual: downFrom D
    , expected: [C, B, A]
    }
  assertEqual
    { actual: downFrom B
    , expected: [A]
    }
  assertEqual
    { actual: downFrom A
    , expected: []
    }

  log "downFromIncluding"
  assertEqual
    { actual: downFromIncluding D
    , expected: [D, C, B, A]
    }
  assertEqual
    { actual: downFromIncluding B
    , expected: [B, A]
    }
  assertEqual
    { actual: downFromIncluding A
    , expected: [A]
    }

  log "defaultCardinality is stack safe"
  assertEqual
    { actual: unwrap (defaultCardinality :: Cardinality Upto100k)
    , expected: 100001
    }

  log "defaultToEnum is stack safe"
  assertEqual
    { actual: defaultToEnum 100000
    , expected: Just (Upto100k 100000)
    }

  log "defaultFromEnum is stack safe"
  assertEqual
    { actual: defaultFromEnum (Upto100k 100000)
    , expected: 100000
    }
  
  log "charToEnum"
  assertEqual
    { actual: Nothing :: Maybe Char
    , expected: toEnum (top :: Int)
    }

  log "charToEnum"
  assertEqual
    { actual: Just 'a'
    , expected: toEnum (fromEnum 'a')
    }

  log "Char boundaries (bottom, top, out-of-range)"
  assertEqual { actual: fromEnum (bottom :: Char), expected: 0 }
  assertEqual { actual: fromEnum '\x0000', expected: 0 }
  assertEqual { actual: toEnum 0, expected: Just '\x0000' }
  assertEqual { actual: pred '\x0000', expected: Nothing }
  assertEqual { actual: succ '\x0000', expected: Just '\x0001' }
  assertEqual { actual: pred =<< succ '\x0000', expected: Just '\x0000' }

  assertEqual { actual: fromEnum (top :: Char), expected: 65535 }
  assertEqual { actual: fromEnum '\xffff', expected: 65535 }
  assertEqual { actual: toEnum 65535, expected: Just '\xffff' }
  assertEqual { actual: succ '\xffff', expected: Nothing }
  assertEqual { actual: pred '\xffff', expected: Just '\xfffe' }
  assertEqual { actual: succ =<< pred '\xffff', expected: Just '\xffff' }

  assertEqual { actual: toEnum (-1) :: Maybe Char, expected: Nothing }
  assertEqual { actual: toEnum 65536 :: Maybe Char, expected: Nothing }
  assertEqual { actual: toEnum (bottom :: Int) :: Maybe Char, expected: Nothing }
  assertEqual { actual: toEnumWithDefaults 'a' 'z' (-1), expected: 'a' }
  assertEqual { actual: toEnumWithDefaults 'a' 'z' 65536, expected: 'z' }
  assertEqual { actual: toEnumWithDefaults 'a' 'z' 98, expected: 'b' }

  log "Char ASCII and multi-byte UTF-8 boundaries"
  assertEqual { actual: fromEnum 'a', expected: 97 }
  assertEqual { actual: toEnum 97, expected: Just 'a' }
  assertEqual { actual: succ 'a', expected: Just 'b' }
  assertEqual { actual: pred 'b', expected: Just 'a' }

  assertEqual { actual: fromEnum '\x007f', expected: 127 }
  assertEqual { actual: toEnum 127, expected: Just '\x007f' }
  assertEqual { actual: succ '\x007f', expected: Just '\x0080' }
  assertEqual { actual: pred '\x0080', expected: Just '\x007f' }

  assertEqual { actual: fromEnum 'é', expected: 233 }
  assertEqual { actual: toEnum 233, expected: Just 'é' }
  assertEqual { actual: succ 'é', expected: Just 'ê' }
  assertEqual { actual: pred 'ê', expected: Just 'é' }

  assertEqual { actual: fromEnum '\x00ff', expected: 255 }
  assertEqual { actual: succ '\x00ff', expected: Just '\x0100' }
  assertEqual { actual: pred '\x0100', expected: Just '\x00ff' }

  assertEqual { actual: fromEnum '\x07ff', expected: 0x07ff }
  assertEqual { actual: succ '\x07ff', expected: Just '\x0800' }
  assertEqual { actual: pred '\x0800', expected: Just '\x07ff' }

  assertEqual { actual: fromEnum '€', expected: 0x20ac }
  assertEqual { actual: toEnum 0x20ac, expected: Just '€' }
  assertEqual { actual: pred =<< succ '€', expected: Just '€' }

  assertEqual { actual: fromEnum '中', expected: 0x4e2d }
  assertEqual { actual: toEnum 0x4e2d, expected: Just '中' }
  assertEqual { actual: fromEnum <$> succ '中', expected: Just 0x4e2e }
  assertEqual { actual: fromEnum <$> pred '中', expected: Just 0x4e2c }

  log "Char UTF-16 surrogate boundaries (0xD800..0xDFFF)"
  assertEqual { actual: fromEnum <$> (toEnum 0xd7ff :: Maybe Char), expected: Just 0xd7ff }
  assertEqual { actual: fromEnum <$> (succ =<< (toEnum 0xd7ff :: Maybe Char)), expected: Just 0xd800 }

  assertEqual { actual: fromEnum <$> (toEnum 0xd800 :: Maybe Char), expected: Just 0xd800 }
  assertEqual { actual: fromEnum <$> (pred =<< (toEnum 0xd800 :: Maybe Char)), expected: Just 0xd7ff }
  assertEqual { actual: fromEnum <$> (succ =<< (toEnum 0xd800 :: Maybe Char)), expected: Just 0xd801 }
  assertEqual { actual: fromEnum <$> (pred =<< succ =<< (toEnum 0xd800 :: Maybe Char)), expected: Just 0xd800 }

  assertEqual { actual: fromEnum <$> (toEnum 0xdc00 :: Maybe Char), expected: Just 0xdc00 }
  assertEqual { actual: fromEnum <$> (pred =<< (toEnum 0xdc00 :: Maybe Char)), expected: Just 0xdbff }
  assertEqual { actual: fromEnum <$> (succ =<< (toEnum 0xdc00 :: Maybe Char)), expected: Just 0xdc01 }
  assertEqual { actual: fromEnum <$> (pred =<< succ =<< (toEnum 0xdc00 :: Maybe Char)), expected: Just 0xdc00 }

  assertEqual { actual: fromEnum <$> (toEnum 0xdfff :: Maybe Char), expected: Just 0xdfff }
  assertEqual { actual: fromEnum <$> (pred =<< (toEnum 0xdfff :: Maybe Char)), expected: Just 0xdffe }
  assertEqual { actual: fromEnum <$> (succ =<< (toEnum 0xdfff :: Maybe Char)), expected: Just 0xe000 }
  assertEqual { actual: fromEnum <$> (pred =<< (toEnum 0xe000 :: Maybe Char)), expected: Just 0xdfff }

  assertEqual
    { actual: ((<) <$> (toEnum 0xd7ff :: Maybe Char) <*> (toEnum 0xd800 :: Maybe Char))
    , expected: Just true
    }
  assertEqual
    { actual: ((<) <$> (toEnum 0xd800 :: Maybe Char) <*> (toEnum 0xdc00 :: Maybe Char))
    , expected: Just true
    }
  assertEqual
    { actual: ((<) <$> (toEnum 0xdc00 :: Maybe Char) <*> (toEnum 0xdfff :: Maybe Char))
    , expected: Just true
    }
  assertEqual
    { actual: ((<) <$> (toEnum 0xdfff :: Maybe Char) <*> (toEnum 0xe000 :: Maybe Char))
    , expected: Just true
    }
  assertEqual
    { actual: map fromEnum <$> (enumFromTo <$> (toEnum 0xd7fe :: Maybe Char) <*> (toEnum 0xd802 :: Maybe Char))
    , expected: Just [0xd7fe, 0xd7ff, 0xd800, 0xd801, 0xd802]
    }
  assertEqual
    { actual: map fromEnum <$> (enumFromTo <$> (toEnum 0xdffe :: Maybe Char) <*> (toEnum 0xe001 :: Maybe Char))
    , expected: Just [0xdffe, 0xdfff, 0xe000, 0xe001]
    }
  assertEqual
    { actual: map fromEnum <$> (enumFromTo <$> (toEnum 0xd801 :: Maybe Char) <*> (toEnum 0xd7fe :: Maybe Char))
    , expected: Just [0xd801, 0xd800, 0xd7ff, 0xd7fe]
    }
