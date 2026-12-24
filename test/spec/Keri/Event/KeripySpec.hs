module Keri.Event.KeripySpec (spec) where

import Data.Aeson (Object, decodeStrict, withObject, (.:))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Keri.Event
import Keri.Event.Keripy (keripyEvents)
import Keri.Event.Serialize (serializeEvent)
import Keri.Event.Version (mkVersion)
import Numeric (readHex)
import Test.Hspec

-- | What an event says, whatever the order of its fields.
readEvent :: ByteString -> Maybe Event
readEvent raw = decodeStrict raw >>= parseMaybe (withObject "event" event)
  where
    event :: Object -> Parser Event
    event o = do
        t <- o .: "t"
        version <- o .: "v"
        digest <- o .: "d"
        prefix <- o .: "i"
        sequenceNumber <- number "s"
        anchors <- o .: "a"
        case t :: Text of
            "ixn" -> do
                priorDigest <- o .: "p"
                pure (Interaction InteractionData{..})
            "icp" -> do
                (signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold) <-
                    signing
                witnesses <- o .: "b"
                config <- o .: "c"
                pure (Inception InceptionData{..})
            "rot" -> do
                priorDigest <- o .: "p"
                (signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold) <-
                    signing
                witnessesRemoved <- o .: "br"
                witnessesAdded <- o .: "ba"
                pure (Rotation RotationData{..})
            _ -> fail "another event"
      where
        signing =
            (,,,,)
                <$> number "kt"
                <*> o .: "k"
                <*> number "nt"
                <*> o .: "n"
                <*> number "bt"
        number k =
            o .: k >>= \h -> case readHex (T.unpack h) of
                [(n, "")] -> pure n
                _ -> fail "not a number"

spec :: Spec
spec = describe "events made by KERIpy" $
    for_ (zip [1 :: Int ..] (map encodeUtf8 keripyEvents)) $ \(n, raw) ->
        it ("are written the same, byte for byte: " <> show n) $ do
            serializeEvent <$> readEvent raw `shouldBe` Just raw
            BS.take 17 (BS.drop 6 raw) `shouldBe` version (BS.length raw)
  where
    version = BS.pack . map (fromIntegral . fromEnum) . T.unpack . mkVersion
