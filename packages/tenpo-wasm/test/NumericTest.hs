module NumericTest
  ( prop_i32Add,
    prop_i32Sub,
    prop_i32Mul,
    prop_i32DivU,
    prop_i32DivS,
    prop_i32RemS,
    prop_i32Shl,
    prop_i32ShrS,
    prop_i32Rotl,
    prop_i32Clz,
    prop_i32Ctz,
    prop_i32Popcnt,
    prop_i32LtS,
    prop_i64Add,
    prop_i64Mul,
    prop_i64ShrU,
    prop_i64LtU,
    prop_f64Add,
    prop_f64Mul,
    prop_f32Add,
    prop_extendI32S,
    prop_wrapI64,
    prop_truncSatInRange,
  )
where

import Data.Bits (countLeadingZeros, countTrailingZeros, popCount, rotateL, shiftL, shiftR)
import Data.Int (Int32, Int64)
import Data.Word (Word32, Word64, Word8)
import Support (localGet, runFn, tF32, tF64, tI32, tI64)
import Tenpo.Wasm.Interpreter (Value (F32Val, F64Val, I32Val, I64Val))
import Test.Tasty.QuickCheck (Property, ioProperty, (==>))

-- | Run an instruction of two operands and read the one result.
two :: [Word8] -> [Word8] -> [Word8] -> Value -> Value -> IO (Maybe Value)
two ps r op a b = unwrap <$> runFn ps r [] [localGet 0, localGet 1, op] [a, b]

one :: [Word8] -> [Word8] -> [Word8] -> Value -> IO (Maybe Value)
one ps r op a = unwrap <$> runFn ps r [] [localGet 0, op] [a]

unwrap :: Either String (Either t [Value]) -> Maybe Value
unwrap (Right (Right [v])) = Just v
unwrap _ = Nothing

i32op :: Word8 -> Word32 -> Word32 -> IO (Maybe Value)
i32op op a b = two [tI32, tI32] [tI32] [op] (I32Val a) (I32Val b)

i64op :: Word8 -> Word64 -> Word64 -> IO (Maybe Value)
i64op op a b = two [tI64, tI64] [tI64] [op] (I64Val a) (I64Val b)

s32 :: Word32 -> Int32
s32 = fromIntegral

prop_i32Add, prop_i32Sub, prop_i32Mul :: Word32 -> Word32 -> Property
prop_i32Add a b = ioProperty ((== Just (I32Val (a + b))) <$> i32op 0x6A a b)
prop_i32Sub a b = ioProperty ((== Just (I32Val (a - b))) <$> i32op 0x6B a b)
prop_i32Mul a b = ioProperty ((== Just (I32Val (a * b))) <$> i32op 0x6C a b)

prop_i32DivU :: Word32 -> Word32 -> Property
prop_i32DivU a b = b /= 0 ==> ioProperty ((== Just (I32Val (a `quot` b))) <$> i32op 0x6E a b)

prop_i32DivS :: Word32 -> Word32 -> Property
prop_i32DivS a b =
  (b /= 0 && not (s32 a == minBound && s32 b == -1)) ==>
    ioProperty ((== Just (I32Val (fromIntegral (s32 a `quot` s32 b)))) <$> i32op 0x6D a b)

prop_i32RemS :: Word32 -> Word32 -> Property
prop_i32RemS a b =
  (b /= 0 && s32 b /= -1) ==>
    ioProperty ((== Just (I32Val (fromIntegral (s32 a `rem` s32 b)))) <$> i32op 0x6F a b)

prop_i32Shl :: Word32 -> Word32 -> Property
prop_i32Shl a b = ioProperty ((== Just (I32Val (a `shiftL` fromIntegral (b `mod` 32)))) <$> i32op 0x74 a b)

prop_i32ShrS :: Word32 -> Word32 -> Property
prop_i32ShrS a b =
  ioProperty ((== Just (I32Val (fromIntegral (s32 a `shiftR` fromIntegral (b `mod` 32))))) <$> i32op 0x75 a b)

prop_i32Rotl :: Word32 -> Word32 -> Property
prop_i32Rotl a b = ioProperty ((== Just (I32Val (a `rotateL` fromIntegral (b `mod` 32)))) <$> i32op 0x77 a b)

prop_i32Clz, prop_i32Ctz, prop_i32Popcnt :: Word32 -> Property
prop_i32Clz a = ioProperty ((== Just (I32Val (fromIntegral (countLeadingZeros a)))) <$> one [tI32] [tI32] [0x67] (I32Val a))
prop_i32Ctz a = ioProperty ((== Just (I32Val (fromIntegral (countTrailingZeros a)))) <$> one [tI32] [tI32] [0x68] (I32Val a))
prop_i32Popcnt a = ioProperty ((== Just (I32Val (fromIntegral (popCount a)))) <$> one [tI32] [tI32] [0x69] (I32Val a))

prop_i32LtS :: Word32 -> Word32 -> Property
prop_i32LtS a b = ioProperty ((== Just (I32Val (if s32 a < s32 b then 1 else 0))) <$> i32op 0x48 a b)

prop_i64Add, prop_i64Mul, prop_i64ShrU :: Word64 -> Word64 -> Property
prop_i64Add a b = ioProperty ((== Just (I64Val (a + b))) <$> i64op 0x7C a b)
prop_i64Mul a b = ioProperty ((== Just (I64Val (a * b))) <$> i64op 0x7E a b)
prop_i64ShrU a b = ioProperty ((== Just (I64Val (a `shiftR` fromIntegral (b `mod` 64)))) <$> i64op 0x88 a b)

prop_i64LtU :: Word64 -> Word64 -> Property
prop_i64LtU a b =
  ioProperty
    ( (== Just (I32Val (if a < b then 1 else 0)))
        <$> two [tI64, tI64] [tI32] [0x54] (I64Val a) (I64Val b)
    )

-- | The same result, where two NaNs count as equal.
same :: Double -> Maybe Value -> Bool
same x (Just (F64Val y)) = (isNaN x && isNaN y) || x == y
same _ _ = False

prop_f64Add, prop_f64Mul :: Double -> Double -> Property
prop_f64Add a b = ioProperty (same (a + b) <$> two [tF64, tF64] [tF64] [0xA0] (F64Val a) (F64Val b))
prop_f64Mul a b = ioProperty (same (a * b) <$> two [tF64, tF64] [tF64] [0xA2] (F64Val a) (F64Val b))

prop_f32Add :: Float -> Float -> Property
prop_f32Add a b =
  ioProperty
    ( ( \case
          Just (F32Val y) -> (isNaN (a + b) && isNaN y) || a + b == y
          _ -> False
      )
        <$> two [tF32, tF32] [tF32] [0x92] (F32Val a) (F32Val b)
    )

prop_extendI32S :: Word32 -> Property
prop_extendI32S a = ioProperty ((== Just (I64Val (fromIntegral (fromIntegral a :: Int32) :: Word64))) <$> one [tI32] [tI64] [0xAC] (I32Val a))

prop_wrapI64 :: Word64 -> Property
prop_wrapI64 a = ioProperty ((== Just (I32Val (fromIntegral a))) <$> one [tI64] [tI32] [0xA7] (I64Val a))

-- | i32.trunc_sat_f64_s agrees with truncation where the value is in range.
prop_truncSatInRange :: Int32 -> Bool -> Property
prop_truncSatInRange n frac =
  let d = fromIntegral n + (if frac && n >= 0 then 0.5 else 0) :: Double
      expected = fromIntegral (truncate d :: Int64) :: Word32
   in ioProperty ((== Just (I32Val expected)) <$> one [tF64] [tI32] [0xFC, 2] (F64Val d))
