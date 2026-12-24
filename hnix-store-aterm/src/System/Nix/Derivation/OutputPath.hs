{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Output paths of input-addressed derivations
module System.Nix.Derivation.OutputPath
  ( inputAddressedDerivation
  ) where

import Crypto.Hash (SHA256, hash)
import Data.ByteString (ByteString)
import Data.Dependent.Sum (DSum(..))
import Data.Map qualified
import Data.Set (Set)
import Data.Text.Encoding qualified
import Data.Text.Lazy qualified
import Data.Text.Lazy.Builder qualified
import System.Nix.Derivation
import System.Nix.Derivation.ATerm (buildDerivation)
import System.Nix.Derivation.Traditional (withoutName)
import System.Nix.Hash (HashAlgo(..))
import System.Nix.OutputName (OutputName, outputNameToText, outputStoreObjectName)
import System.Nix.StorePath (StoreDir, InvalidNameError, StorePath, storePathToText)
import System.Nix.StorePath.ContentAddressed (makeStorePath)

-- | Compute the output paths of an input-addressed derivation and add them
-- to its outputs and environment. Inputs that are outputs of other
-- derivations aren't supported.
inputAddressedDerivation
  :: StoreDir
  -> Derivation' (Set StorePath) (Set OutputName)
  -> Either InvalidNameError Derivation
inputAddressedDerivation storeDir drv = do
  outputPaths <- Data.Map.traverseWithKey (\outputName () -> outputPath outputName) outputNames
  pure drv
    { inputs = derivationInputs
    , outputs = DerivationType_InputAddressing :=> fmap InputAddressedDerivationOutput outputPaths
    , env = fmap (storePathToText storeDir) (byText outputPaths) <> env drv
    }
 where
  outputNames = Data.Map.fromSet (const ()) (outputs drv)
  derivationInputs = DerivationInputs { srcs = inputs drv, drvs = mempty }
  byText = Data.Map.mapKeys outputNameToText
  -- The output paths depend on this hash, so they are empty in the hashed text.
  derivationHash =
    hash @ByteString @SHA256
    . Data.Text.Encoding.encodeUtf8
    . Data.Text.Lazy.toStrict
    . Data.Text.Lazy.Builder.toLazyText
    . buildDerivation storeDir
    $ withoutName drv
        { inputs = derivationInputs
        , outputs = FreeformDerivationOutput Nothing Nothing <$ outputNames
        , env = ("" <$ byText outputNames) <> env drv
        }
  outputPath outputName =
    makeStorePath
      storeDir
      ("output:" <> Data.Text.Encoding.encodeUtf8 (outputNameToText outputName))
      (HashAlgo_SHA256 :=> derivationHash)
      <$> outputStoreObjectName (name drv) outputName
