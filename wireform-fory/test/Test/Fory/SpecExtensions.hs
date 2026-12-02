{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Tests for the four xlang-spec features layered on top of the
primitive value layer:

* Reference tracking ('VV.RefVal' / 'F.Shared').
* Meta-string deduplication.
* 'NAMED_COMPATIBLE_STRUCT' with a shared 'TypeDef'.
* One-dimensional primitive arrays.
-}
module Test.Fory.SpecExtensions (tests) where

import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Storable qualified as VS
import Data.Word (Word16, Word32, Word64, Word8)
import Fory.Class qualified as F
import Fory.Decode qualified as D
import Fory.Encode qualified as E
import Fory.Struct qualified as ST
import Fory.TypeId qualified as T
import Fory.Value qualified as VV
import Hedgehog qualified as H
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Syd
import Test.Syd.Hedgehog ()


tests :: Spec
tests =
  describe "Fory.SpecExtensions" $
    sequence_
      [ refTrackingTests
      , metaShareTests
      , compatibleStructTests
      , primitiveArrayTests
      , xlangV2Tests
      ]


-- ---------------------------------------------------------------------------
-- Reference tracking
-- ---------------------------------------------------------------------------

refTrackingTests :: Spec
refTrackingTests =
  describe "reference tracking" $
    sequence_
      [ it "RefVal first occurrence round-trips" $ do
          let v = VV.RefVal 7 (VV.StringVal "hello")
          case D.decode (E.encode v) of
            -- the user's '7' is remapped to the wire ref id (0 here).
            Right (VV.RefVal 0 (VV.StringVal "hello")) -> pure ()
            Right other -> expectationFailure $ "unexpected " ++ show other
            Left e -> expectationFailure e
      , it "back-reference shares payload bytes" $ do
          let inner = VV.StringVal "lots of repeated content here"
              tagged = VV.RefVal 1 inner
              shared = VV.ListVal (V.fromList [tagged, tagged, tagged])
              unshared =
                VV.ListVal (V.fromList [inner, inner, inner])
              sharedBytes = BS.length (E.encode shared)
              unsharedBytes = BS.length (E.encode unshared)
          ( if (sharedBytes < unsharedBytes)
              then pure ()
              else
                expectationFailure
                  ( "expected sharing to shrink wire size; shared="
                      ++ show sharedBytes
                      ++ " unshared="
                      ++ show unsharedBytes
                  )
            )
      , it "back-reference round-trips structurally" $ do
          let inner = VV.StringVal "shared"
              tagged = VV.RefVal 1 inner
              v = VV.ListVal (V.fromList [tagged, tagged])
          case D.decode (E.encode v) of
            Right (VV.ListVal xs)
              | V.length xs == 2 -> do
                  -- both elements decode to a RefVal wrapping the same
                  -- inner string; the wire id is 0 on first occurrence
                  -- and 0 on the back-reference (resolved to the same
                  -- recorded value).
                  case (xs V.! 0, xs V.! 1) of
                    (VV.RefVal 0 v0, VV.RefVal 0 v1) -> do
                      v0 `shouldBe` inner
                      v1 `shouldBe` inner
                    _ -> expectationFailure $ "unexpected " ++ show xs
            Right other -> expectationFailure $ "unexpected " ++ show other
            Left e -> expectationFailure e
      , it "Shared newtype convenience round-trips" $ do
          let s :: F.Shared Int
              s = F.Shared 42 9
              encoded = F.encodeFory s
          (F.decodeFory encoded :: Either String (F.Shared Int))
            `shouldBe` Right (F.Shared 0 9)
      , it "RefVal of arbitrary inner round-trips structurally" $
          H.property $ do
            n <- H.forAll (Gen.int32 (Range.linear 0 1000))
            let v = VV.RefVal (fromIntegral n) (VV.Int32Val n)
            case D.decode (E.encode v) of
              Right (VV.RefVal _ inner) -> inner H.=== VV.Int32Val n
              other -> do
                H.annotate (show other)
                H.failure
      ]


-- ---------------------------------------------------------------------------
-- Meta-string deduplication
-- ---------------------------------------------------------------------------

metaShareTests :: Spec
metaShareTests =
  describe "meta-string deduplication" $
    sequence_
      [ it "two structs of the same type share namespace + type-name" $ do
          let mkS =
                VV.StructVal
                  "long.namespace.path.example"
                  "MyStruct"
                  (V.fromList [("a_field_with_a_long_name", VV.Int32Val 1)])
              two = VV.ListVal (V.fromList [mkS, mkS])
              one = VV.ListVal (V.fromList [mkS])
              twoBytes = BS.length (E.encode two)
              oneBytes = BS.length (E.encode one)
              -- Naive (no-dedup) cost would be ~2x. With dedup,
              -- additional cost is per-back-reference (1-2 bytes).
              overheadBound = 16
          ( if (twoBytes - oneBytes <= overheadBound)
              then pure ()
              else
                expectationFailure
                  ( "dedup should keep two copies within "
                      ++ show overheadBound
                      ++ " bytes of one; one="
                      ++ show oneBytes
                      ++ " two="
                      ++ show twoBytes
                  )
            )
      , it "round-trip preserves struct identity through dedup" $ do
          let s1 =
                VV.StructVal
                  "Foo.Bar"
                  "Baz"
                  (V.fromList [("x", VV.Int32Val 7)])
              s2 =
                VV.StructVal
                  "Foo.Bar"
                  "Baz"
                  (V.fromList [("x", VV.Int32Val 9)])
              v = VV.ListVal (V.fromList [s1, s2, s1])
          D.decode (E.encode v) `shouldBe` Right v
      ]


-- ---------------------------------------------------------------------------
-- NAMED_COMPATIBLE_STRUCT + TypeDef
-- ---------------------------------------------------------------------------

compatibleStructTests :: Spec
compatibleStructTests =
  describe "NAMED_COMPATIBLE_STRUCT" $
    sequence_
      [ it "single CompatibleStructVal round-trips" $ do
          let v =
                VV.CompatibleStructVal
                  "x.y"
                  "T"
                  ( V.fromList
                      [ ("a", VV.Int32Val 1)
                      , ("b", VV.StringVal "hi")
                      ]
                  )
          D.decode (E.encode v) `shouldBe` Right v
      , it "TypeDef shared across two occurrences" $ do
          let mk a b =
                VV.CompatibleStructVal
                  "x.y"
                  "T"
                  ( V.fromList
                      [ ("a", VV.Int32Val a)
                      , ("b", VV.StringVal b)
                      ]
                  )
              v = VV.ListVal (V.fromList [mk 1 "x", mk 2 "y"])
          D.decode (E.encode v) `shouldBe` Right v
      , it "schema sharing shrinks wire size" $ do
          let mk i =
                VV.CompatibleStructVal
                  "long.namespace"
                  "ManyFields"
                  ( V.fromList
                      [ ("first_field", VV.Int32Val i)
                      , ("second_field_name", VV.Int64Val (fromIntegral i))
                      , ("third_field_name", VV.StringVal "x")
                      , ("fourth_field_name", VV.BoolVal (even i))
                      ]
                  )
              two = VV.ListVal (V.fromList [mk 1, mk 2])
              one = VV.ListVal (V.fromList [mk 1])
              twoBytes = BS.length (E.encode two)
              oneBytes = BS.length (E.encode one)
          ( if (twoBytes - oneBytes <= 32)
              then pure ()
              else
                expectationFailure
                  ( "schema sharing should keep second copy small; one="
                      ++ show oneBytes
                      ++ " two="
                      ++ show twoBytes
                  )
            )
      , it "random CompatibleStructVal round-trips" $ H.property $ do
          n <- H.forAll (Gen.int (Range.linear 0 6))
          fields <- H.forAll $ Gen.list (Range.singleton n) $ do
            nm <- Gen.text (Range.linear 1 12) Gen.alpha
            x <- Gen.int32 Range.linearBounded
            pure (nm, VV.Int32Val x)
          let v = VV.CompatibleStructVal "ns" "T" (V.fromList fields)
          H.tripping v E.encode D.decode
      ]


-- ---------------------------------------------------------------------------
-- Primitive arrays
-- ---------------------------------------------------------------------------

primitiveArrayTests :: Spec
primitiveArrayTests =
  describe "primitive 1-D arrays" $
    sequence_
      [ it "BoolArray round-trips" $
          rt (VV.BoolArrayVal (VS.fromList [1, 0, 1]))
      , it "Int8Array round-trips" $
          rt (VV.Int8ArrayVal (VS.fromList ([-128, -1, 0, 1, 127] :: [Int8])))
      , it "Int16Array round-trips" $
          rt (VV.Int16ArrayVal (VS.fromList ([-32768, 0, 32767] :: [Int16])))
      , it "Int32Array round-trips" $
          rt (VV.Int32ArrayVal (VS.fromList ([minBound, 0, maxBound] :: [Int32])))
      , it "Int64Array round-trips" $
          rt (VV.Int64ArrayVal (VS.fromList ([minBound, 0, maxBound] :: [Int64])))
      , it "Uint8Array round-trips" $
          rt (VV.Uint8ArrayVal (VS.fromList ([0, 128, 255] :: [Word8])))
      , it "Uint16Array round-trips" $
          rt (VV.Uint16ArrayVal (VS.fromList ([0, 32768, 65535] :: [Word16])))
      , it "Uint32Array round-trips" $
          rt (VV.Uint32ArrayVal (VS.fromList ([0, 1, maxBound] :: [Word32])))
      , it "Uint64Array round-trips" $
          rt (VV.Uint64ArrayVal (VS.fromList ([0, 1, maxBound] :: [Word64])))
      , it "Float32Array round-trips" $
          rt (VV.Float32ArrayVal (VS.fromList [-1.5, 0, 3.14]))
      , it "Float64Array round-trips" $
          rt (VV.Float64ArrayVal (VS.fromList [-1.5e300, 0, 3.14e-200]))
      , it "Int32Array is denser than equivalent ListVal of Int32Val" $ do
          let xs :: [Int32]
              xs = [minBound, -1, 0, 1, maxBound]
              listForm = VV.ListVal (V.fromList (map VV.Int32Val xs))
              arrForm = VV.Int32ArrayVal (VS.fromList xs)
              listBytes = BS.length (E.encode listForm)
              arrBytes = BS.length (E.encode arrForm)
          ( if (arrBytes < listBytes)
              then pure ()
              else
                expectationFailure
                  ( "expected array < list; list="
                      ++ show listBytes
                      ++ " arr="
                      ++ show arrBytes
                  )
            )
      , it "Int32Array typeclass wrapper round-trips" $ do
          let xs = F.Int32Array (VS.fromList [1, 2, 3, 4, 5])
          F.decodeFory (F.encodeFory xs) `shouldBe` Right xs
      , it "Float64Array typeclass wrapper round-trips" $ do
          let xs = F.Float64Array (VS.fromList [1.0, 2.5, -3.75])
          F.decodeFory (F.encodeFory xs) `shouldBe` Right xs
      , it "random Int32Array round-trips" $ H.property $ do
          xs <-
            H.forAll $
              Gen.list
                (Range.linear 0 32)
                (Gen.int32 Range.linearBounded)
          let v = VV.Int32ArrayVal (VS.fromList xs)
          H.tripping v E.encode D.decode
      , it "random Float64Array round-trips (excluding NaN)" $
          H.property $ do
            xs <-
              H.forAll $
                Gen.list
                  (Range.linear 0 32)
                  (Gen.double (Range.linearFracFrom 0 (-1e9) 1e9))
            let v = VV.Float64ArrayVal (VS.fromList xs)
            H.tripping v E.encode D.decode
      ]
  where
    rt :: VV.Value -> IO ()
    rt v = D.decode (E.encode v) `shouldBe` Right v


-- These frames were generated by Apache Fory's Rust implementation at
-- f25a91a2e34151439868665c535a8b53cd9a4187 in xlang, same-schema mode.
xlangV2Tests :: Spec
xlangV2Tests =
  describe "Fory 2.0 xlang" $ do
    it "reads and writes the Rust scalar and null frames" $ do
      let registry = ST.emptyV2StructRegistry
      checkV2Golden registry (VV.VarInt32Val 42) (BS.pack [0x41, 0xff, 5, 0x54])
      checkV2Golden registry (VV.BoolVal True) (BS.pack [0x41, 0xff, 1, 1])
      checkV2Golden registry (VV.StringVal "tea") (BS.pack [0x41, 0xff, 21, 14, 116, 101, 97])
      checkV2Golden registry VV.NoneVal (BS.pack [0x41, 0xfd])
      E.encode (VV.VarInt32Val 42) `shouldBe` BS.pack [0x02, 0xff, 5, 0x54]
    it "reads and writes the Rust registered struct with both nullable layouts" $ do
      registry <- exampleV2Registry
      let first = itemV2 42 "tea" VV.NoneVal (VV.Int16Val (-7))
          second = itemV2 (-1) "olá" (VV.StringVal "kit") VV.NoneVal
          prefix =
            [ 0x41
            , 0xff
            , 0x1e
            , 0x0c
            , 0x04
            , 0xd9
            , 0x11
            , 0x21
            , 0x5d
            , 0x16
            , 0x00
            , 0x06
            , 0x03
            , 0x22
            , 0x64
            , 0x60
            , 0x2a
            , 0x6c
            , 0x96
            , 0x9f
            ]
          firstBytes = BS.pack (prefix ++ [0x54, 0xff, 0xf9, 0xff, 0x0e, 0x74, 0x65, 0x61, 0xfd])
          secondBytes = BS.pack (prefix ++ [0x01, 0xfd, 0x12, 0x6f, 0x6c, 0xc3, 0xa1, 0xff, 0x0e, 0x6b, 0x69, 0x74])
      -- Both encodings represent the same namespace. The Rust writer uses
      -- AllToLowerSpecial and Wireform uses LowerSpecial for this input.
      let wireformMeta bytes = BS.take 4 bytes <> BS.cons 1 (BS.drop 5 bytes)
      E.encodeV2 registry first `shouldBe` Right (wireformMeta firstBytes)
      E.encodeV2 registry second `shouldBe` Right (wireformMeta secondBytes)
      D.decodeV2 registry firstBytes `shouldBe` Right first
      D.decodeV2 registry secondBytes `shouldBe` Right second
      D.decodeV2 registry (wireformMeta firstBytes) `shouldBe` Right first
      mapM_
        (\size -> isLeft (D.decodeV2 registry (BS.take size firstBytes)) `shouldBe` True)
        [0 .. BS.length firstBytes - 1]
      isLeft (D.decodeV2 ST.emptyV2StructRegistry firstBytes) `shouldBe` True
      isLeft (D.decodeV2 registry (BS.take 16 firstBytes <> BS.cons 0 (BS.drop 17 firstBytes))) `shouldBe` True
    it "uses the Fory 2.0 schema hash even for an empty registered struct" $ do
      let schema = ST.mkSchema "wireform" "Empty" []
          value = VV.RegisteredStructVal "wireform" "Empty" V.empty
          rustBytes =
            BS.pack
              [ 0x41
              , 0xff
              , 0x1e
              , 0x0c
              , 0x04
              , 0xd9
              , 0x11
              , 0x21
              , 0x5d
              , 0x16
              , 0x00
              , 0x08
              , 0x03
              , 0x91
              , 0x8f
              , 0x9e
              , 0x00
              , 0x3a
              , 0xa1
              , 0xe9
              , 0x0b
              ]
      registry <- either fail pure (ST.registerV2Struct schema ST.emptyV2StructRegistry)
      D.decodeV2 registry rustBytes `shouldBe` Right value
      E.encodeV2 registry value `shouldBe` Right (BS.take 4 rustBytes <> BS.cons 1 (BS.drop 5 rustBytes))
    it "rejects legacy and out-of-band frames, invalid scalars and trailing bytes" $ do
      let registry = ST.emptyV2StructRegistry
      mapM_
        (\header -> isLeft (D.decodeV2 registry (BS.pack [header, 0xfd])) `shouldBe` True)
        [0x02, 0x03, 0x40, 0x43, 0x45, 0x81]
      isLeft (D.decode (BS.pack [0x43, 0xff, 5, 0x54])) `shouldBe` True
      isLeft (D.decodeV2 registry (BS.pack [0x41, 0xfd, 0])) `shouldBe` True
      isLeft (D.decodeV2 registry (BS.pack [0x41, 0xff, 1, 2])) `shouldBe` True
      isLeft (D.decodeV2 registry (BS.pack [0x41, 0xff, 12, 0x80, 0x80, 0x80, 0x80, 0x10])) `shouldBe` True
      isLeft (D.decodeV2 registry (BS.pack [0x41, 0xff, 30, 2, 0, 0xff])) `shouldBe` True
    it "reads Latin-1 and UTF-16 and returns an error for an invalid surrogate" $ do
      let registry = ST.emptyV2StructRegistry
      D.decodeV2 registry (BS.pack [0x41, 0xff, 21, 4, 0xe9]) `shouldBe` Right (VV.StringVal "é")
      D.decodeV2 registry (BS.pack [0x41, 0xff, 21, 9, 0x03, 0x26]) `shouldBe` Right (VV.StringVal "☃")
      isLeft (D.decodeV2 registry (BS.pack [0x41, 0xff, 21, 9, 0x00, 0xd8])) `shouldBe` True
    it "rejects unsupported values and missing, mismatched or duplicate struct fields" $ do
      registry <- exampleV2Registry
      let wrong = itemV2 42 "tea" VV.NoneVal (VV.Int64Val (-7))
          missing = VV.RegisteredStructVal "wireform" "Item" V.empty
          duplicate = case itemV2 42 "tea" VV.NoneVal (VV.Int16Val (-7)) of
            VV.RegisteredStructVal ns name fields ->
              VV.RegisteredStructVal ns name (fields V.// [(3, ("id", VV.VarInt32Val 43))])
            value -> value
      mapM_
        (\value -> isLeft (E.encodeV2 registry value) `shouldBe` True)
        [VV.ListVal V.empty, wrong, missing, duplicate]


checkV2Golden :: ST.V2StructRegistry -> VV.Value -> BS.ByteString -> IO ()
checkV2Golden registry value bytes = do
  E.encodeV2 registry value `shouldBe` Right bytes
  D.decodeV2 registry bytes `shouldBe` Right value


exampleV2Registry :: IO ST.V2StructRegistry
exampleV2Registry = do
  let schema =
        ST.mkSchema
          "wireform"
          "Item"
          [("label", T.STRING), ("note", T.STRING), ("id", T.VARINT32), ("rank", T.INT16)]
      nullable field = field {ST.fsNullable = ST.fsName field `elem` ["note", "rank"]}
  case ST.registerV2Struct
    schema {ST.ssFields = V.map nullable (ST.ssFields schema)}
    ST.emptyV2StructRegistry of
    Right registry -> pure registry
    Left err -> fail err


itemV2 :: Int32 -> Text -> VV.Value -> VV.Value -> VV.Value
itemV2 ident label note rank =
  VV.RegisteredStructVal "wireform" "Item" $
    V.fromList [("id", VV.VarInt32Val ident), ("rank", rank), ("label", VV.StringVal label), ("note", note)]
