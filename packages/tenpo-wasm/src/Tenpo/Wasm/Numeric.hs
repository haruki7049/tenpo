-- | The numeric instructions: their types and their meaning on the raw
-- 64-bit representation of values. An @i32@ and the bits of an @f32@ sit in the
-- low 32 bits with the high bits zero; an @f64@ is its bits.
module Tenpo.Wasm.Numeric
  ( NumSig (..),
    NumOp (..),
    numericOp,
    isNaN32,
    isNaN64,
  )
where

import Data.Bits
  ( complement,
    countLeadingZeros,
    countTrailingZeros,
    popCount,
    rotateL,
    rotateR,
    shiftL,
    shiftR,
    xor,
    (.&.),
    (.|.),
  )
import Data.Int (Int32, Int64, Int8, Int16)
import Data.Word (Word16, Word32, Word64)
import GHC.Float
  ( castDoubleToWord64,
    castFloatToWord32,
    castWord32ToFloat,
    castWord64ToDouble,
    double2Float,
    float2Double,
    int2Double,
    int2Float,
  )
import Tenpo.Wasm.Structure (NumType (F32, F64, I32, I64))
import Tenpo.Wasm.Trap (Trap (TrapIntegerDivideByZero, TrapIntegerOverflow, TrapInvalidConversion))

-- | The operand types and the result type.
data NumSig = NumSig
  { nsIn :: [NumType],
    nsOut :: NumType
  }
  deriving (Eq, Show)

-- | The meaning of a numeric instruction.
data NumOp
  = Unary (Word64 -> Word64)
  | Binary (Word64 -> Word64 -> Word64)
  | UnaryTrap (Word64 -> Either Trap Word64)
  | BinaryTrap (Word64 -> Word64 -> Either Trap Word64)

-- * Representation

w32 :: Word64 -> Word32
w32 = fromIntegral

r32 :: Word32 -> Word64
r32 = fromIntegral

s32 :: Word64 -> Int32
s32 = fromIntegral

fromS32 :: Int32 -> Word64
fromS32 = fromIntegral . (fromIntegral :: Int32 -> Word32)

s64 :: Word64 -> Int64
s64 = fromIntegral

fromS64 :: Int64 -> Word64
fromS64 = fromIntegral

bool :: Bool -> Word64
bool True = 1
bool False = 0

f32 :: Word64 -> Float
f32 = castWord32ToFloat . w32

fromF32 :: Float -> Word64
fromF32 = r32 . castFloatToWord32

f64 :: Word64 -> Double
f64 = castWord64ToDouble

fromF64 :: Double -> Word64
fromF64 = castDoubleToWord64

-- | Whether the bits are those of a NaN @f32@.
isNaN32 :: Word32 -> Bool
isNaN32 = isNaN . castWord32ToFloat

-- | Whether the bits are those of a NaN @f64@.
isNaN64 :: Word64 -> Bool
isNaN64 = isNaN . castWord64ToDouble

signBit32 :: Word32
signBit32 = 0x80000000

signBit64 :: Word64
signBit64 = 0x8000000000000000

canonicalNaN32 :: Word64
canonicalNaN32 = 0x7fc00000

canonicalNaN64 :: Word64
canonicalNaN64 = 0x7ff8000000000000

-- * The table

-- | The type and the meaning of the numeric instruction with this opcode:
-- @0x45@ to @0xC4@, and @0x100@ to @0x107@ for the saturating conversions.
numericOp :: Word16 -> Maybe (NumSig, NumOp)
numericOp op
  | op == 0x45 = Just (NumSig [I32] I32, Unary (bool . (== 0) . w32))
  | op >= 0x46 && op <= 0x4F = Just (NumSig [I32, I32] I32, Binary (cmpI32 !! idx 0x46))
  | op == 0x50 = Just (NumSig [I64] I32, Unary (bool . (== 0)))
  | op >= 0x51 && op <= 0x5A = Just (NumSig [I64, I64] I32, Binary (cmpI64 !! idx 0x51))
  | op >= 0x5B && op <= 0x60 = Just (NumSig [F32, F32] I32, Binary (cmpF32 !! idx 0x5B))
  | op >= 0x61 && op <= 0x66 = Just (NumSig [F64, F64] I32, Binary (cmpF64 !! idx 0x61))
  | op >= 0x67 && op <= 0x69 = Just (NumSig [I32] I32, Unary (unI32 !! idx 0x67))
  | op >= 0x6A && op <= 0x78 = Just (NumSig [I32, I32] I32, binI32 !! idx 0x6A)
  | op >= 0x79 && op <= 0x7B = Just (NumSig [I64] I64, Unary (unI64 !! idx 0x79))
  | op >= 0x7C && op <= 0x8A = Just (NumSig [I64, I64] I64, binI64 !! idx 0x7C)
  | op >= 0x8B && op <= 0x91 = Just (NumSig [F32] F32, Unary (unF32 !! idx 0x8B))
  | op >= 0x92 && op <= 0x98 = Just (NumSig [F32, F32] F32, Binary (binF32 !! idx 0x92))
  | op >= 0x99 && op <= 0x9F = Just (NumSig [F64] F64, Unary (unF64 !! idx 0x99))
  | op >= 0xA0 && op <= 0xA6 = Just (NumSig [F64, F64] F64, Binary (binF64 !! idx 0xA0))
  | op >= 0xA7 && op <= 0xC4 = conversion op
  | op >= 0x100 && op <= 0x107 = Just (saturating op)
  | otherwise = Nothing
  where
    idx base = fromIntegral (op - base)

-- * Comparisons

cmpI32 :: [Word64 -> Word64 -> Word64]
cmpI32 =
  [ \a b -> bool (w32 a == w32 b),
    \a b -> bool (w32 a /= w32 b),
    \a b -> bool (s32 a < s32 b),
    \a b -> bool (w32 a < w32 b),
    \a b -> bool (s32 a > s32 b),
    \a b -> bool (w32 a > w32 b),
    \a b -> bool (s32 a <= s32 b),
    \a b -> bool (w32 a <= w32 b),
    \a b -> bool (s32 a >= s32 b),
    \a b -> bool (w32 a >= w32 b)
  ]

cmpI64 :: [Word64 -> Word64 -> Word64]
cmpI64 =
  [ \a b -> bool (a == b),
    \a b -> bool (a /= b),
    \a b -> bool (s64 a < s64 b),
    \a b -> bool (a < b),
    \a b -> bool (s64 a > s64 b),
    \a b -> bool (a > b),
    \a b -> bool (s64 a <= s64 b),
    \a b -> bool (a <= b),
    \a b -> bool (s64 a >= s64 b),
    \a b -> bool (a >= b)
  ]

cmpF32 :: [Word64 -> Word64 -> Word64]
cmpF32 = cmpFloat f32

cmpF64 :: [Word64 -> Word64 -> Word64]
cmpF64 = cmpFloat f64

-- | eq, ne, lt, gt, le, ge. A NaN is unequal to everything and unordered.
cmpFloat :: (RealFloat a) => (Word64 -> a) -> [Word64 -> Word64 -> Word64]
cmpFloat f =
  [ \a b -> bool (f a == f b),
    \a b -> bool (f a /= f b),
    \a b -> bool (f a < f b),
    \a b -> bool (f a > f b),
    \a b -> bool (f a <= f b),
    \a b -> bool (f a >= f b)
  ]

-- * Integer instructions

unI32 :: [Word64 -> Word64]
unI32 =
  [ r32 . fromIntegral . countLeadingZeros . w32,
    r32 . fromIntegral . countTrailingZeros . w32,
    r32 . fromIntegral . popCount . w32
  ]

unI64 :: [Word64 -> Word64]
unI64 =
  [ fromIntegral . countLeadingZeros,
    fromIntegral . countTrailingZeros,
    fromIntegral . popCount
  ]

binI32 :: [NumOp]
binI32 =
  [ Binary (\a b -> r32 (w32 a + w32 b)),
    Binary (\a b -> r32 (w32 a - w32 b)),
    Binary (\a b -> r32 (w32 a * w32 b)),
    BinaryTrap
      ( \a b ->
          let x = s32 a
              y = s32 b
           in if y == 0
                then Left TrapIntegerDivideByZero
                else
                  if x == minBound && y == -1
                    then Left TrapIntegerOverflow
                    else Right (fromS32 (x `quot` y))
      ),
    BinaryTrap
      ( \a b ->
          if w32 b == 0 then Left TrapIntegerDivideByZero else Right (r32 (w32 a `quot` w32 b))
      ),
    BinaryTrap
      ( \a b ->
          if s32 b == 0 then Left TrapIntegerDivideByZero else Right (fromS32 (s32 a `rem` s32 b))
      ),
    BinaryTrap
      ( \a b ->
          if w32 b == 0 then Left TrapIntegerDivideByZero else Right (r32 (w32 a `rem` w32 b))
      ),
    Binary (\a b -> a .&. b),
    Binary (\a b -> a .|. b),
    Binary (\a b -> a `xor` b),
    Binary (\a b -> r32 (w32 a `shiftL` fromIntegral (w32 b .&. 31))),
    Binary (\a b -> fromS32 (s32 a `shiftR` fromIntegral (w32 b .&. 31))),
    Binary (\a b -> r32 (w32 a `shiftR` fromIntegral (w32 b .&. 31))),
    Binary (\a b -> r32 (w32 a `rotateL` fromIntegral (w32 b .&. 31))),
    Binary (\a b -> r32 (w32 a `rotateR` fromIntegral (w32 b .&. 31)))
  ]

binI64 :: [NumOp]
binI64 =
  [ Binary (+),
    Binary (-),
    Binary (*),
    BinaryTrap
      ( \a b ->
          let x = s64 a
              y = s64 b
           in if y == 0
                then Left TrapIntegerDivideByZero
                else
                  if x == minBound && y == -1
                    then Left TrapIntegerOverflow
                    else Right (fromS64 (x `quot` y))
      ),
    BinaryTrap (\a b -> if b == 0 then Left TrapIntegerDivideByZero else Right (a `quot` b)),
    BinaryTrap (\a b -> if b == 0 then Left TrapIntegerDivideByZero else Right (fromS64 (s64 a `rem` s64 b))),
    BinaryTrap (\a b -> if b == 0 then Left TrapIntegerDivideByZero else Right (a `rem` b)),
    Binary (.&.),
    Binary (.|.),
    Binary xor,
    Binary (\a b -> a `shiftL` fromIntegral (b .&. 63)),
    Binary (\a b -> fromS64 (s64 a `shiftR` fromIntegral (b .&. 63))),
    Binary (\a b -> a `shiftR` fromIntegral (b .&. 63)),
    Binary (\a b -> a `rotateL` fromIntegral (b .&. 63)),
    Binary (\a b -> a `rotateR` fromIntegral (b .&. 63))
  ]

-- * Floating-point instructions

unF32 :: [Word64 -> Word64]
unF32 =
  [ \a -> r32 (w32 a .&. complement signBit32),
    \a -> r32 (w32 a `xor` signBit32),
    fromF32 . roundVia ceiling . f32,
    fromF32 . roundVia floor . f32,
    fromF32 . roundVia truncate . f32,
    fromF32 . roundVia round . f32,
    fromF32 . sqrt . f32
  ]

unF64 :: [Word64 -> Word64]
unF64 =
  [ \a -> a .&. complement signBit64,
    \a -> a `xor` signBit64,
    fromF64 . roundVia ceiling . f64,
    fromF64 . roundVia floor . f64,
    fromF64 . roundVia truncate . f64,
    fromF64 . roundVia round . f64,
    fromF64 . sqrt . f64
  ]

binF32 :: [Word64 -> Word64 -> Word64]
binF32 =
  [ \a b -> fromF32 (f32 a + f32 b),
    \a b -> fromF32 (f32 a - f32 b),
    \a b -> fromF32 (f32 a * f32 b),
    \a b -> fromF32 (f32 a / f32 b),
    \a b -> minMax True fromF32 canonicalNaN32 (f32 a) (f32 b),
    \a b -> minMax False fromF32 canonicalNaN32 (f32 a) (f32 b),
    \a b -> r32 ((w32 a .&. complement signBit32) .|. (w32 b .&. signBit32))
  ]

binF64 :: [Word64 -> Word64 -> Word64]
binF64 =
  [ \a b -> fromF64 (f64 a + f64 b),
    \a b -> fromF64 (f64 a - f64 b),
    \a b -> fromF64 (f64 a * f64 b),
    \a b -> fromF64 (f64 a / f64 b),
    \a b -> minMax True fromF64 canonicalNaN64 (f64 a) (f64 b),
    \a b -> minMax False fromF64 canonicalNaN64 (f64 a) (f64 b),
    \a b -> (a .&. complement signBit64) .|. (b .&. signBit64)
  ]

-- | Round to an integral value with the given rounding, keeping the sign of
-- a zero result and leaving NaN and the infinities alone.
roundVia :: (RealFloat a) => (a -> Integer) -> a -> a
roundVia f x
  | isNaN x || isInfinite x = x
  | r == 0 = if isNegativeZero x || x < 0 then -0 else 0
  | otherwise = r
  where
    r = fromInteger (f x)

-- | min (when the flag is set) or max. A NaN on either side gives the
-- canonical NaN, and -0 is below +0.
minMax :: (RealFloat a) => Bool -> (a -> Word64) -> Word64 -> a -> a -> Word64
minMax isMin toBits nan a b
  | isNaN a || isNaN b = nan
  | a == 0 && b == 0 =
      toBits
        ( if isMin
            then (if isNegativeZero a then a else b)
            else (if isNegativeZero a then b else a)
        )
  | isMin = toBits (if a < b then a else b)
  | otherwise = toBits (if a > b then a else b)

-- * Conversions

conversion :: Word16 -> Maybe (NumSig, NumOp)
conversion op = case op of
  0xA7 -> un [I64] I32 (r32 . w32)
  0xA8 -> trapUn [F32] I32 (truncTo True 32 . f32)
  0xA9 -> trapUn [F32] I32 (truncTo False 32 . f32)
  0xAA -> trapUn [F64] I32 (truncTo True 32 . f64)
  0xAB -> trapUn [F64] I32 (truncTo False 32 . f64)
  0xAC -> un [I32] I64 (fromS64 . fromIntegral . s32)
  0xAD -> un [I32] I64 id
  0xAE -> trapUn [F32] I64 (truncTo True 64 . f32)
  0xAF -> trapUn [F32] I64 (truncTo False 64 . f32)
  0xB0 -> trapUn [F64] I64 (truncTo True 64 . f64)
  0xB1 -> trapUn [F64] I64 (truncTo False 64 . f64)
  0xB2 -> un [I32] F32 (fromF32 . int2Float . fromIntegral . s32)
  0xB3 -> un [I32] F32 (fromF32 . int2Float . fromIntegral . w32)
  0xB4 -> un [I64] F32 (fromF32 . i64ToFloat)
  0xB5 -> un [I64] F32 (fromF32 . u64ToFloat)
  0xB6 -> un [F64] F32 (fromF32 . double2Float . f64)
  0xB7 -> un [I32] F64 (fromF64 . int2Double . fromIntegral . s32)
  0xB8 -> un [I32] F64 (fromF64 . int2Double . fromIntegral . w32)
  0xB9 -> un [I64] F64 (fromF64 . i64ToDouble)
  0xBA -> un [I64] F64 (fromF64 . u64ToDouble)
  0xBB -> un [F32] F64 (fromF64 . float2Double . f32)
  0xBC -> un [F32] I32 id
  0xBD -> un [F64] I64 id
  0xBE -> un [I32] F32 id
  0xBF -> un [I64] F64 id
  0xC0 -> un [I32] I32 (fromS32 . fromIntegral . (fromIntegral :: Word64 -> Int8))
  0xC1 -> un [I32] I32 (fromS32 . fromIntegral . (fromIntegral :: Word64 -> Int16))
  0xC2 -> un [I64] I64 (fromS64 . fromIntegral . (fromIntegral :: Word64 -> Int8))
  0xC3 -> un [I64] I64 (fromS64 . fromIntegral . (fromIntegral :: Word64 -> Int16))
  0xC4 -> un [I64] I64 (fromS64 . fromIntegral . s32)
  _ -> Nothing
  where
    un ins out f = Just (NumSig ins out, Unary f)
    trapUn ins out f = Just (NumSig ins out, UnaryTrap f)

i64ToFloat :: Word64 -> Float
i64ToFloat = int2Float . fromIntegral . s64

i64ToDouble :: Word64 -> Double
i64ToDouble = int2Double . fromIntegral . s64

-- | An unsigned 64-bit integer to a float, rounded once: a value with the top
-- bit set is halved with the lost bit kept as a sticky bit, converted, and
-- doubled.
u64ToFloat :: Word64 -> Float
u64ToFloat x
  | x < signBit64 = i64ToFloat x
  | otherwise = 2 * i64ToFloat ((x `shiftR` 1) .|. (x .&. 1))

u64ToDouble :: Word64 -> Double
u64ToDouble x
  | x < signBit64 = i64ToDouble x
  | otherwise = 2 * i64ToDouble ((x `shiftR` 1) .|. (x .&. 1))

-- | Truncate a float to an integer of the given width (signed or not), or trap.
truncTo :: (RealFloat a) => Bool -> Int -> a -> Either Trap Word64
truncTo signed width x
  | isNaN x = Left TrapInvalidConversion
  | isInfinite x = Left TrapIntegerOverflow
  | t < lo || t > hi = Left TrapIntegerOverflow
  | otherwise = Right (fromInteger (if t < 0 then t + 2 ^ (64 :: Int) else t) .&. mask)
  where
    t = truncate x :: Integer
    (lo, hi)
      | signed = (negate (2 ^ (width - 1)), 2 ^ (width - 1) - 1)
      | otherwise = (0, 2 ^ width - 1)
    mask = if width == 32 then 0xFFFFFFFF else maxBound

-- | The saturating conversions @0xFC 0@ to @0xFC 7@.
saturating :: Word16 -> (NumSig, NumOp)
saturating op = case op - 0x100 of
  0 -> (NumSig [F32] I32, Unary (sat True 32 . f32))
  1 -> (NumSig [F32] I32, Unary (sat False 32 . f32))
  2 -> (NumSig [F64] I32, Unary (sat True 32 . f64))
  3 -> (NumSig [F64] I32, Unary (sat False 32 . f64))
  4 -> (NumSig [F32] I64, Unary (sat True 64 . f32))
  5 -> (NumSig [F32] I64, Unary (sat False 64 . f32))
  6 -> (NumSig [F64] I64, Unary (sat True 64 . f64))
  _ -> (NumSig [F64] I64, Unary (sat False 64 . f64))

-- | Truncate and clamp into the range; a NaN becomes 0.
sat :: (RealFloat a) => Bool -> Int -> a -> Word64
sat signed width x
  | isNaN x = 0
  | x > 0 && isInfinite x = fromInteger hi .&. mask
  | x < 0 && isInfinite x = fromInteger lo .&. mask
  | otherwise =
      let t = max lo (min hi (truncate x :: Integer))
       in fromInteger (if t < 0 then t + 2 ^ (64 :: Int) else t) .&. mask
  where
    (lo, hi)
      | signed = (negate (2 ^ (width - 1)), 2 ^ (width - 1) - 1)
      | otherwise = (0, 2 ^ width - 1) :: (Integer, Integer)
    mask = if width == 32 then 0xFFFFFFFF else maxBound :: Word64
