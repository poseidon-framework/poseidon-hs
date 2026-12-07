{-# LANGUAGE DeriveAnyClass    #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

module Poseidon.Core.ColumnTypesSSF where

import           Poseidon.Core.AccessionIDs
import           Poseidon.Core.ColumnTypesUtils

import           Control.DeepSeq                (NFData (..))
import           Data.Char                      (isHexDigit)
import qualified Data.Csv                       as Csv
import qualified Data.Text                      as T
import qualified Data.Text.Read                 as T
import           Data.Time                      (Day)
import           Data.Time.Format               (defaultTimeLocale, formatTime,
                                                 parseTimeM)
import           GHC.Generics                   (Generic)
import           Network.URI                    (isURIReference)

-- | A datatype for the udg .ssf column
data SSFUDG =
      SSFMinus
    | SSFHalf
    | SSFPlus
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable SSFUDG where
    make _ x
        | x == "minus" = pure SSFMinus
        | x == "half"  = pure SSFHalf
        | x == "plus"  = pure SSFPlus
        | otherwise    = fail $ "udg is set to " ++ show x ++ ". " ++
                                "That is not in the allowed set [minus, half, plus]."
instance Suspicious SSFUDG where inspect _ = Nothing
instance Show SSFUDG where
    show SSFMinus = "minus"
    show SSFHalf  = "half"
    show SSFPlus  = "plus"
instance Csv.ToField SSFUDG where   toField x = Csv.toField $ show x
instance FromFieldVersioned SSFUDG where parseFieldVersioned pv = parseTypeCSV pv "udg"

-- | A datatype for the library_built .ssf column
data SSFLibraryBuilt =
      SSFDS
    | SSFSS
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable SSFLibraryBuilt where
    make _ x
        | x == "ds"    = pure SSFDS
        | x == "ss"    = pure SSFSS
        | otherwise    = fail $ "library_built is set to " ++ show x ++ ". " ++
                                "That is not in [ds, ss]."
instance Suspicious SSFLibraryBuilt where inspect _ = Nothing
instance Show SSFLibraryBuilt where
    show SSFDS = "ds"
    show SSFSS = "ss"
instance Csv.ToField SSFLibraryBuilt where   toField x = Csv.toField $ show x
instance FromFieldVersioned SSFLibraryBuilt where parseFieldVersioned pv = parseTypeCSV pv "library_built"

-- | A datatype for the sample_accession .ssf column
newtype SSFAccessionIDSample = SSFAccessionIDSample AccessionID
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFAccessionIDSample where
    make _ x = do
        accID <- makeAccessionID x
        return $ SSFAccessionIDSample accID
instance Suspicious SSFAccessionIDSample where
    inspect (SSFAccessionIDSample x) =
        case x of
            (INSDCBioSample _) -> Nothing
            (INSDCSample _)    -> Nothing
            i                  -> Just ["sample_accession " ++ show i ++ " is not a correct INSDC \
                                         \biosample/sample accession."]
instance Show SSFAccessionIDSample where
    show (SSFAccessionIDSample x) = show x
instance Csv.ToField SSFAccessionIDSample where   toField x  = Csv.toField $ show x
instance FromFieldVersioned SSFAccessionIDSample where parseFieldVersioned pv = parseTypeCSV pv "sample_accession"

-- | A datatype for the study_accession .ssf column
newtype SSFAccessionIDStudy = SSFAccessionIDStudy AccessionID
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFAccessionIDStudy where
    make _ x = do
        accID <- makeAccessionID x
        return $ SSFAccessionIDStudy accID
instance Suspicious SSFAccessionIDStudy where
    inspect (SSFAccessionIDStudy x) =
        case x of
            (INSDCProject _) -> Nothing
            (INSDCStudy _)   -> Nothing
            i                -> Just ["study_accession " ++ show i ++ " is not a correct INSDC \
                                       \project/study accession."]
instance Show SSFAccessionIDStudy where
    show (SSFAccessionIDStudy x) = show x
instance Csv.ToField SSFAccessionIDStudy where   toField x  = Csv.toField $ show x
instance FromFieldVersioned SSFAccessionIDStudy where parseFieldVersioned pv = parseTypeCSV pv "study_accession"

-- | A datatype for the run_accession .ssf column
newtype SSFAccessionIDRun = SSFAccessionIDRun AccessionID
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFAccessionIDRun where
    make _ x = do
        accID <- makeAccessionID x
        return $ SSFAccessionIDRun accID
instance Suspicious SSFAccessionIDRun where
    inspect (SSFAccessionIDRun x) =
        case x of
            (INSDCRun _) -> Nothing
            i            -> Just ["run_accession " ++ show i ++ " is not a correct INSDC \
                                   \run accession."]
instance Show SSFAccessionIDRun where
    show (SSFAccessionIDRun x) = show x
instance Csv.ToField SSFAccessionIDRun where   toField x  = Csv.toField $ show x
instance FromFieldVersioned SSFAccessionIDRun where parseFieldVersioned pv = parseTypeCSV pv "run_accession"

-- | A datatype for the sample_alias .ssf column
newtype SSFSampleAlias = SSFSampleAlias T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFSampleAlias "sample_alias")

-- | A datatype for the secondary_sample_accession .ssf column
newtype SSFSecondarySampleAccession = SSFSecondarySampleAccession T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFSecondarySampleAccession "secondary_sample_accession")

-- | A datatype for the first_public .ssf column
newtype SSFFirstPublicSimpleDate = SSFFirstPublicSimpleDate Day
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFFirstPublicSimpleDate where
    make _ x = do
          case parseTimeM False defaultTimeLocale "%Y-%-m-%-d" (T.unpack x) :: Maybe Day of
            Nothing -> fail $ "first_public date " ++ T.unpack x ++
                              " is not a correct date in the format YYYY-MM-DD."
            Just d  -> pure (SSFFirstPublicSimpleDate d)
instance Suspicious SSFFirstPublicSimpleDate where inspect _ = Nothing
instance Show SSFFirstPublicSimpleDate where
    show (SSFFirstPublicSimpleDate x) = formatTime defaultTimeLocale "%Y-%-m-%-d" x
instance Csv.ToField SSFFirstPublicSimpleDate where
    toField (SSFFirstPublicSimpleDate x) = Csv.toField $ show x
instance FromFieldVersioned SSFFirstPublicSimpleDate where
    parseFieldVersioned pv = parseTypeCSV pv "first_public"

-- | A datatype for the last_updated .ssf column
newtype SSFLastUpdatedSimpleDate = SSFLastUpdatedSimpleDate Day
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFLastUpdatedSimpleDate where
    make _ x = do
          case parseTimeM False defaultTimeLocale "%Y-%-m-%-d" (T.unpack x) :: Maybe Day of
            Nothing -> fail $ "last_updated date " ++ T.unpack x ++
                              " is not a correct date in the format YYYY-MM-DD."
            Just d  -> pure (SSFLastUpdatedSimpleDate d)
instance Suspicious SSFLastUpdatedSimpleDate where inspect _ = Nothing
instance Show SSFLastUpdatedSimpleDate where
    show (SSFLastUpdatedSimpleDate x) = formatTime defaultTimeLocale "%Y-%-m-%-d" x
instance Csv.ToField SSFLastUpdatedSimpleDate where
    toField (SSFLastUpdatedSimpleDate x) = Csv.toField $ show x
instance FromFieldVersioned SSFLastUpdatedSimpleDate where
    parseFieldVersioned pv = parseTypeCSV pv "last_updated"

-- | A datatype for the instrument_model .ssf column
newtype SSFInstrumentModel = SSFInstrumentModel T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFInstrumentModel "instrument_model")

-- | A datatype for the library_layout .ssf column
newtype SSFLibraryLayout = SSFLibraryLayout T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFLibraryLayout "library_layout")

-- | A datatype for the library_source .ssf column
newtype SSFLibrarySource = SSFLibrarySource T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFLibrarySource "library_source")

-- | A datatype for the instrument_platform .ssf column
newtype SSFInstrumentPlatform = SSFInstrumentPlatform T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFInstrumentPlatform "instrument_platform")

-- | A datatype for the library_name .ssf column
newtype SSFLibraryName = SSFLibraryName T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFLibraryName "library_name")

-- | A datatype for the library_strategy .ssf column
newtype SSFLibraryStrategy = SSFLibraryStrategy T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''SSFLibraryStrategy "library_strategy")

-- | A datatype for the fastq_ftp .ssf column
newtype SSFFastqFTPURI = SSFFastqFTPURI T.Text
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFFastqFTPURI where
    make _ x
        | isURIReference (T.unpack x) = pure $ SSFFastqFTPURI x
        | otherwise                   = fail $ "fastq_ftp entry " ++ show x ++
                                               " is not a well-structured URI."
instance Suspicious SSFFastqFTPURI where inspect _ = Nothing
instance Show SSFFastqFTPURI where show (SSFFastqFTPURI x) = T.unpack x
instance Csv.ToField SSFFastqFTPURI where toField x = Csv.toField $ show x
instance FromFieldVersioned SSFFastqFTPURI where parseFieldVersioned pv = parseTypeCSV pv "fastq_ftp"

-- | A datatype for the fastq_aspera .ssf column
newtype SSFFastqASPERAURI = SSFFastqASPERAURI T.Text
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFFastqASPERAURI where
    make _ x
        | isURIReference (T.unpack x) = pure $ SSFFastqASPERAURI x
        | otherwise                   = fail $ "fastq_aspera entry " ++ show x ++
                                               " is not a well-structured URI."
instance Suspicious SSFFastqASPERAURI where inspect _ = Nothing
instance Show SSFFastqASPERAURI where show (SSFFastqASPERAURI x) = T.unpack x
instance Csv.ToField SSFFastqASPERAURI where toField x = Csv.toField $ show x
instance FromFieldVersioned SSFFastqASPERAURI where parseFieldVersioned pv = parseTypeCSV pv "fastq_aspera"

-- | A datatype for the fastq_bytes .ssf column
newtype SSFFastqBytes = SSFFastqBytes Integer deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFFastqBytes where
    make _ x =
        case T.decimal x of
            Left e -> fail $ "fastq_bytes can not be converted to Integer because " ++ e
            Right (num, "") -> pure $ SSFFastqBytes num
            Right (_, rest) -> fail $ "fastq_bytes can not be converted to Integer, because of a trailing " ++ show rest
instance Suspicious SSFFastqBytes where inspect _ = Nothing
instance Show SSFFastqBytes where          show (SSFFastqBytes x) = show x
instance Csv.ToField SSFFastqBytes where   toField (SSFFastqBytes x) = Csv.toField x
instance FromFieldVersioned SSFFastqBytes where parseFieldVersioned pv = parseTypeCSV pv "fastq_bytes"

-- | A datatype for the fastq_md5 .ssf column
newtype SSFFastqMD5 = SSFFastqMD5 T.Text deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFFastqMD5 where
    make _ x
        | isMD5Hash x = pure $ SSFFastqMD5 x
        | otherwise   = fail $ "fastq_md5 " ++ show x ++
                               " does not contain a well-structured MD5 hash"
isMD5Hash :: T.Text -> Bool
isMD5Hash x = T.length x == 32 && T.all isHexDigit x
instance Suspicious SSFFastqMD5 where inspect _ = Nothing
instance Show SSFFastqMD5 where show (SSFFastqMD5 x) = T.unpack x
instance Csv.ToField SSFFastqMD5 where   toField x = Csv.toField $ show x
instance FromFieldVersioned SSFFastqMD5 where parseFieldVersioned pv = parseTypeCSV pv "fastq_md5"

-- | A datatype for the fastq_bytes .ssf column
newtype SSFReadCount = SSFReadCount Integer deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFReadCount where
    make _ x =
        case T.signed T.decimal x of -- the ENA uses -1 in case the read count failed
            Left e -> fail $ "read_count can not be converted to Integer because " ++ e
            Right (num, "") ->
                if num >= -1
                then pure (SSFReadCount num)
                else fail $ "read_count " ++ show x ++ " not >0."
            Right (_, rest) -> fail $ "read_count can not be converted to Integer, because of a trailing " ++ show rest
instance Suspicious SSFReadCount where
    inspect (SSFReadCount x)
        | x == -1 = Just ["read_count is set to -1, which indicates a missing value."]
        | otherwise = pure []
instance Show SSFReadCount where          show (SSFReadCount x) = show x
instance Csv.ToField SSFReadCount where   toField (SSFReadCount x) = Csv.toField x
instance FromFieldVersioned SSFReadCount where parseFieldVersioned pv = parseTypeCSV pv "read_count"

-- | A datatype for the submitted_ftp .ssf column
newtype SSFSubmittedFTPURI = SSFSubmittedFTPURI T.Text
    deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFSubmittedFTPURI where
    make _ x
        | isURIReference (T.unpack x) = pure $ SSFSubmittedFTPURI x
        | otherwise                   = fail $ "submitted_ftp entry " ++ show x ++
                                               " is not a well-structured URI."
instance Suspicious SSFSubmittedFTPURI where inspect _ = Nothing
instance Show SSFSubmittedFTPURI where show (SSFSubmittedFTPURI x) = T.unpack x
instance Csv.ToField SSFSubmittedFTPURI where toField x = Csv.toField $ show x
instance FromFieldVersioned SSFSubmittedFTPURI where parseFieldVersioned pv = parseTypeCSV pv "submitted_ftp"

-- | A datatype for the submitted_md5 .ssf column
newtype SSFSubmittedMD5 = SSFSubmittedMD5 T.Text deriving (Eq, Ord, Generic, NFData)

instance Makeable SSFSubmittedMD5 where
    make _ x
        | isMD5Hash x = pure $ SSFSubmittedMD5 x
        | otherwise   = fail $ "submitted_md5 " ++ show x ++
                               " does not contain a well-structured MD5 hash"
instance Suspicious SSFSubmittedMD5 where inspect _ = Nothing
instance Show SSFSubmittedMD5 where show (SSFSubmittedMD5 x) = T.unpack x
instance Csv.ToField SSFSubmittedMD5 where   toField x = Csv.toField $ show x
instance FromFieldVersioned SSFSubmittedMD5 where parseFieldVersioned pv = parseTypeCSV pv "submitted_md5"
