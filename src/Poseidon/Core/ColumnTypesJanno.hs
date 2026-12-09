{-# LANGUAGE DeriveAnyClass    #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}

module Poseidon.Core.ColumnTypesJanno where

import           Poseidon.Core.AccessionIDs
import           Poseidon.Core.ColumnTypesUtils

import           Control.DeepSeq                (NFData (..))
import           Country                        (Country, alphaTwoUpper,
                                                 decodeAlphaTwo)
import qualified Data.Attoparsec.Text           as A
import qualified Data.ByteString.Char8          as B
import qualified Data.ByteString.Short          as SBS
import qualified Data.Csv                       as Csv
import           Data.Scientific                (FPFormat (..), Scientific,
                                                 formatScientific)
import           Data.String                    (IsString (..))
import qualified Data.Text                      as T
import qualified Data.Text.Read                 as T
import           Data.Version                   (makeVersion)
import           GHC.Generics                   (Generic)
import           Network.URI                    (isURIReference)
import           Poseidon.Core.PoseidonVersion
import           SequenceFormats.Eigenstrat     (Sex (..))

-- | A datatype for the Genetic_Sex .janno column
newtype GeneticSex = GeneticSex { sfSex :: Sex } deriving (Eq)

-- Sex (from sequence-formats) has no NFData instance, but it is a plain
-- enumeration, so evaluating it to WHNF is already full evaluation
instance NFData GeneticSex where
    rnf (GeneticSex s) = s `seq` ()

instance Makeable GeneticSex where
    make _ x
        | x == "F"  = pure (GeneticSex Female)
        | x == "M"  = pure (GeneticSex Male)
        | x == "U"  = pure (GeneticSex Unknown)
        | otherwise = fail $ "Genetic_Sex is set to " ++ show x ++ ". " ++
                             "That is not in the allowed set [F, M, U]."
instance Suspicious GeneticSex where inspect _ = Nothing
instance Show GeneticSex where
    show (GeneticSex Female)  = "F"
    show (GeneticSex Male)    = "M"
    show (GeneticSex Unknown) = "U"
instance Ord GeneticSex where
    compare (GeneticSex Female) (GeneticSex Male)    = GT
    compare (GeneticSex Male) (GeneticSex Female)    = LT
    compare (GeneticSex Male) (GeneticSex Unknown)   = GT
    compare (GeneticSex Unknown) (GeneticSex Male)   = LT
    compare (GeneticSex Female) (GeneticSex Unknown) = GT
    compare (GeneticSex Unknown) (GeneticSex Female) = LT
    compare _ _                                      = EQ
instance Csv.ToField GeneticSex where   toField x  = Csv.toField $ show x
instance FromFieldVersioned GeneticSex where parseFieldVersioned pv = parseTypeCSV pv "Genetic_Sex"

-- Stored as an unpinned 'SBS.ShortByteString': a small pinned 'B.ByteString'
-- per row can keep a whole 4 KB block of otherwise dead memory (e.g. parse
-- buffers) alive, because the garbage collector cannot move pinned data.
newtype PoseidonID = PoseidonID SBS.ShortByteString deriving (Eq, Ord, Generic, NFData)

mkPoseidonID :: B.ByteString -> PoseidonID
mkPoseidonID = PoseidonID . SBS.toShort

unPoseidonID :: PoseidonID -> B.ByteString
unPoseidonID (PoseidonID x) = SBS.fromShort x

instance Makeable PoseidonID where
    make _ x = (return . mkPoseidonID . B.pack . T.unpack) x

instance Suspicious PoseidonID where
    inspect = const Nothing

instance Show PoseidonID where
    show x = B.unpack (unPoseidonID x)

instance Csv.ToField PoseidonID where
    toField x = Csv.toField (unPoseidonID x)

instance FromFieldVersioned PoseidonID where
    parseFieldVersioned pv = parseTypeCSV pv "Poseidon_ID"

-- the IsString instance allows us to write PoseidonID "MyID" directly, mainly for testing purposes.
instance IsString PoseidonID where
    fromString = mkPoseidonID . B.pack

-- | A datatype for the Group_Name .janno column
-- Stored as an unpinned 'SBS.ShortByteString', see 'PoseidonID'
newtype GroupName = GroupName SBS.ShortByteString deriving (Eq, Ord, Generic, NFData)

mkGroupName :: B.ByteString -> GroupName
mkGroupName = GroupName . SBS.toShort

unGroupName :: GroupName -> B.ByteString
unGroupName (GroupName x) = SBS.fromShort x

instance Makeable GroupName where
    make _ x = (return . mkGroupName . B.pack . T.unpack) x

instance Suspicious GroupName where
    inspect = const Nothing

instance Show GroupName where
    show x = B.unpack (unGroupName x)

instance Csv.ToField GroupName where
    toField x = Csv.toField (unGroupName x)

instance FromFieldVersioned GroupName where
    parseFieldVersioned pv = parseTypeCSV pv "Group_Name"

-- the IsString instance allows us to write GroupName "MyGroup" directly, mainly for testing purposes.
instance IsString GroupName where
    fromString = mkGroupName . B.pack

-- | A datatype for the Individual_ID .janno column
newtype JannoIndividualID = JannoIndividualID T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoIndividualID "Individual_ID")

-- | A datatype for the Species .janno column
newtype JannoSpecies = JannoSpecies T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoSpecies "Species")

-- | A datatype for the Alternative_IDs .janno column
newtype JannoAlternativeID = JannoAlternativeID T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoAlternativeID "Alternative_IDs")

-- | A datatype for the Alternative_IDs_Context .janno column
newtype JannoAlternativeIDContext = JannoAlternativeIDContext T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoAlternativeIDContext "Alternative_IDs_Context")

-- | A datatype for the Relation_To .janno column
newtype JannoRelationTo = JannoRelationTo T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoRelationTo "Relation_To")

-- | A datatype for the Relation_Degree .janno column
data JannoRelationDegree =
      Identical
    | First
    | Second
    | ThirdToFifth
    | SixthToTenth
    | Unrelated
    | OtherDegree
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoRelationDegree where
    make _ x
        | x == "identical"    = pure Identical
        | x == "first"        = pure First
        | x == "second"       = pure Second
        | x == "thirdToFifth" = pure ThirdToFifth
        | x == "sixthToTenth" = pure SixthToTenth
        | x == "unrelated"    = pure Unrelated -- this should be omitted in the documentation
                                               -- relations of type "unrelated" don't have to be
                                               -- listed explicitly
        | x == "other"        = pure OtherDegree
        | otherwise           = fail $ "Relation_Degree is set to " ++ show x ++ ". " ++
                                       "That is not in the allowed set [identical, first, second, thirdToFifth, sixthToTenth, other]."
instance Suspicious JannoRelationDegree where inspect _ = Nothing
instance Show JannoRelationDegree where
    show Identical    = "identical"
    show First        = "first"
    show Second       = "second"
    show ThirdToFifth = "thirdToFifth"
    show SixthToTenth = "sixthToTenth"
    show Unrelated    = "unrelated"
    show OtherDegree  = "other"
instance Csv.ToField JannoRelationDegree where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoRelationDegree where parseFieldVersioned pv = parseTypeCSV pv "Relation_Degree"

-- | A datatype for the Relation_Type .janno column
newtype JannoRelationType = JannoRelationType T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoRelationType "Relation_Type")

-- | A datatype for the Collection_ID .janno column
newtype JannoCollectionID = JannoCollectionID T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoCollectionID "Collection_ID")

-- | A datatype for the Custodian_Institution .janno column
newtype JannoCustodianInstitution = JannoCustodianInstitution T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoCustodianInstitution "Custodian_Institution")

-- | A datatype for the Cultural_Era .janno column
newtype JannoCulturalEra = JannoCulturalEra T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoCulturalEra "Cultural_Era")

-- | A datatype for the Cultural_Era_URL .janno column
newtype JannoCulturalEraURL = JannoCulturalEraURL T.Text deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoCulturalEraURL where
    make _ x
        | isURIReference (T.unpack x) = pure $ JannoCulturalEraURL x
        | otherwise                   = fail $ "Cultural_Era_URL " ++ show x ++ " is not a well structured URI."
instance Suspicious JannoCulturalEraURL where
    inspect (JannoCulturalEraURL x)
        | T.isInfixOf "n2t.net/ark" x = Nothing
        | T.isInfixOf "chronontology.dainst.org/period" x = Nothing
        | otherwise = Just ["Archaeological_Culture_URL " ++ show x ++ " probably not a valid PeriodO \
                            \or ChronOntology permalink."]
instance Show JannoCulturalEraURL where          show (JannoCulturalEraURL x) = T.unpack x
instance Csv.ToField JannoCulturalEraURL where   toField (JannoCulturalEraURL x) = Csv.toField x
instance FromFieldVersioned JannoCulturalEraURL where parseFieldVersioned pv = parseTypeCSV pv "Cultural_Era_URL"

-- | A datatype for the Archaeological_Culture .janno column
newtype JannoArchaeologicalCulture = JannoArchaeologicalCulture T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoArchaeologicalCulture "Archaeological_Culture")

-- | A datatype for the Archaeological_Culture_URL .janno column
newtype JannoArchaeologicalCultureURL = JannoArchaeologicalCultureURL T.Text deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoArchaeologicalCultureURL where
    make _ x
        | isURIReference (T.unpack x) = pure $ JannoArchaeologicalCultureURL x
        | otherwise                   = fail $ "Archaeological_Culture_URL " ++ show x ++ " is not a well structured URI."
instance Suspicious JannoArchaeologicalCultureURL where
    inspect (JannoArchaeologicalCultureURL x)
        | T.isInfixOf "n2t.net/ark" x = Nothing
        | T.isInfixOf "chronontology.dainst.org/period" x = Nothing
        | otherwise = Just ["Archaeological_Culture_URL " ++ show x ++ " probably not a valid PeriodO \
                            \or ChronOntology permalink."]
instance Show JannoArchaeologicalCultureURL where          show (JannoArchaeologicalCultureURL x) = T.unpack x
instance Csv.ToField JannoArchaeologicalCultureURL where   toField (JannoArchaeologicalCultureURL x) = Csv.toField x
instance FromFieldVersioned JannoArchaeologicalCultureURL where parseFieldVersioned pv = parseTypeCSV pv "Archaeological_Culture_URL"

-- | A datatype for the Country .janno column
newtype JannoCountry = JannoCountry T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoCountry "Country")

-- | A datatype for countries in ISO-alpha2 code format
newtype JannoCountryISO = JannoCountryISO Country deriving (Eq, Ord, Generic, NFData)

instance Show JannoCountryISO where
    show (JannoCountryISO x) = T.unpack $ alphaTwoUpper x
instance Makeable JannoCountryISO where
    make _ x = case decodeAlphaTwo x of
        Nothing -> fail $
            "Country_ISO is set to " ++ show x ++ ". " ++
            "That is not a valid ISO-alpha2 code describing an existing country."
        Just c  -> return $ JannoCountryISO c
instance Suspicious JannoCountryISO where inspect _ = Nothing
instance Csv.ToField JannoCountryISO where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoCountryISO where parseFieldVersioned pv = parseTypeCSV pv "Country_ISO"

-- | A datatype for the Location .janno column
newtype JannoLocation = JannoLocation T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoLocation "Location")

-- | A datatype for the Site .janno column
newtype JannoSite = JannoSite T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoSite "Site")

-- | A datatype for the Latitude .janno column
newtype JannoLatitude = JannoLatitude Scientific deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoLatitude where
    make _ x =
        case A.parseOnly parseScientific x of
            Left e -> fail $ "Latitude can not be converted to decimal because " ++ e
            Right num ->
                if num >= -90 && num <= 90
                then pure (JannoLatitude num)
                else fail $ "Latitude " ++ show x ++ " not between -90 and 90"
instance Suspicious JannoLatitude where inspect _ = Nothing
instance Show JannoLatitude where          show (JannoLatitude x) = formatScientific Fixed Nothing x
instance Csv.ToField JannoLatitude where   toField (JannoLatitude x) = B.pack (formatScientific Fixed Nothing x)
instance FromFieldVersioned JannoLatitude where parseFieldVersioned pv = parseTypeCSV pv "Latitude"

parseScientific :: A.Parser Scientific
parseScientific = A.skipSpace *> A.scientific <* A.skipSpace <* A.endOfInput

-- | A datatype for the Longitude .janno column
newtype JannoLongitude = JannoLongitude Scientific deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoLongitude where
    make _ x =
        case A.parseOnly parseScientific x of
            Left e -> fail $ "Longitude can not be converted to decimal because " ++ e
            Right num ->
                if num >= -180 && num <= 180
                then pure (JannoLongitude num)
                else fail $ "Longitude " ++ show x ++ " not between -180 and 180"
instance Suspicious JannoLongitude where inspect _ = Nothing
instance Show JannoLongitude where          show (JannoLongitude x) = formatScientific Fixed Nothing x
instance Csv.ToField JannoLongitude where   toField (JannoLongitude x) = B.pack (formatScientific Fixed Nothing x)
instance FromFieldVersioned JannoLongitude where parseFieldVersioned pv = parseTypeCSV pv "Longitude"

-- | A datatype for the Date_Type .janno column
data JannoDateType =
      C14
    | Contextual
    | Modern
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoDateType where
    make _ x
        | x == "C14"        = pure C14
        | x == "contextual" = pure Contextual
        | x == "modern"     = pure Modern
        | otherwise         = fail $ "Date_Type is set to " ++ show x ++ ". " ++
                                     "That is not in the allowed set [C14, contextual, modern]."
instance Suspicious JannoDateType where inspect _ = Nothing
instance Show JannoDateType where
    show C14        = "C14"
    show Contextual = "contextual"
    show Modern     = "modern"
instance Csv.ToField JannoDateType where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoDateType where parseFieldVersioned pv = parseTypeCSV pv "Date_Type"

-- | A datatype for the Date_C14_Labnr .janno column
newtype JannoDateC14Labnr = JannoDateC14Labnr T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoDateC14Labnr "Date_C14_Labnr")

-- | A datatype for the Date_C14_Uncal_BP .janno column
newtype JannoDateC14UncalBP = JannoDateC14UncalBP Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDateC14UncalBP where
    make _ x =
        case T.decimal x of
            Left e -> fail $ "Date_C14_Uncal_BP can not be converted to Int because " ++ e
            Right (num, "") -> pure $ JannoDateC14UncalBP num
            Right (_, rest) -> fail $ "Date_C14_Uncal_BP can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoDateC14UncalBP where
    inspect (JannoDateC14UncalBP x)
        | x >= 60000 = Just ["Date_C14_Uncal_BP is " ++ show x ++", so >60k years and thus beyond the \
                             \pratical limit of radiocarbon dating."]
        | otherwise = Nothing
instance Show JannoDateC14UncalBP where          show (JannoDateC14UncalBP x) = show x
instance Csv.ToField JannoDateC14UncalBP where   toField (JannoDateC14UncalBP x) = Csv.toField x
instance FromFieldVersioned JannoDateC14UncalBP where parseFieldVersioned pv = parseTypeCSV pv "Date_C14_Uncal_BP"

-- | A datatype for the Date_C14_Uncal_BP_Err .janno column
newtype JannoDateC14UncalBPErr = JannoDateC14UncalBPErr Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDateC14UncalBPErr where
    make _ x =
        case T.decimal x of
            Left e -> fail $ "Date_C14_Uncal_BP_Err can not be converted to Int because " ++ e
            Right (num, "") -> pure $ JannoDateC14UncalBPErr num
            Right (_, rest) -> fail $ "Date_C14_Uncal_BP_Err can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoDateC14UncalBPErr where inspect _ = Nothing
instance Show JannoDateC14UncalBPErr where          show (JannoDateC14UncalBPErr x) = show x
instance Csv.ToField JannoDateC14UncalBPErr where   toField (JannoDateC14UncalBPErr x) = Csv.toField x
instance FromFieldVersioned JannoDateC14UncalBPErr where parseFieldVersioned pv = parseTypeCSV pv "Date_C14_Uncal_BP_Err"

-- | A datatype for the Date_BC_AD_Start .janno column
newtype JannoDateBCADStart = JannoDateBCADStart Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDateBCADStart where
    make _ x =
        let curYear = 2024 -- the current year
        in case T.signed T.decimal x of
            Left e -> fail $ "Date_BC_AD_Start can not be converted to Int because " ++ e
            Right (num, "") ->
                if num >= curYear
                then fail $ "Date_BC_AD_Start " ++ show x ++ " later than " ++ show curYear ++ ", which is impossible. " ++
                   "Did you accidentally enter a BP date?"
                else pure $ JannoDateBCADStart num
            Right (_, rest) -> fail $ "Date_BC_AD_Start can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoDateBCADStart where inspect _ = Nothing
instance Show JannoDateBCADStart where          show (JannoDateBCADStart x) = show x
instance Csv.ToField JannoDateBCADStart where   toField (JannoDateBCADStart x) = Csv.toField x
instance FromFieldVersioned JannoDateBCADStart where parseFieldVersioned pv = parseTypeCSV pv "Date_BC_AD_Start"

-- | A datatype for the Date_BC_AD_Median .janno column
newtype JannoDateBCADMedian = JannoDateBCADMedian Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDateBCADMedian where
    make _ x =
        let curYear = 2024 -- the current year
        in case T.signed T.decimal x of
            Left e -> fail $ "Date_BC_AD_Median can not be converted to Int because " ++ e
            Right (num, "") ->
                if num >= curYear
                then fail $ "Date_BC_AD_Median " ++ show x ++ " later than " ++ show curYear ++ ", which is impossible. " ++
                   "Did you accidentally enter a BP date?"
                else pure $ JannoDateBCADMedian num
            Right (_, rest) -> fail $ "Date_BC_AD_Median can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoDateBCADMedian where inspect _ = Nothing
instance Show JannoDateBCADMedian where          show (JannoDateBCADMedian x) = show x
instance Csv.ToField JannoDateBCADMedian where   toField (JannoDateBCADMedian x) = Csv.toField x
instance FromFieldVersioned JannoDateBCADMedian where parseFieldVersioned pv = parseTypeCSV pv "Date_BC_AD_Median"

-- | A datatype for the Date_BC_AD_Stop .janno column
newtype JannoDateBCADStop = JannoDateBCADStop Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDateBCADStop where
    make _ x =
        let curYear = 2024 -- the current year
        in case T.signed T.decimal x of
            Left e -> fail $ "Date_BC_AD_Stop can not be converted to Int because " ++ e
            Right (num, "") ->
                if num >= curYear
                then fail $ "Date_BC_AD_Stop " ++ show x ++ " later than " ++ show curYear ++ ", which is impossible. " ++
                   "Did you accidentally enter a BP date?"
                else pure $ JannoDateBCADStop num
            Right (_, rest) -> fail $ "Date_BC_AD_Stop can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoDateBCADStop where inspect _ = Nothing
instance Show JannoDateBCADStop where          show (JannoDateBCADStop x) = show x
instance Csv.ToField JannoDateBCADStop where   toField (JannoDateBCADStop x) = Csv.toField x
instance FromFieldVersioned JannoDateBCADStop where parseFieldVersioned pv = parseTypeCSV pv "Date_BC_AD_Stop"

-- | A datatype for the Chromosomal_Anomalies .janno column
newtype JannoChromosomalAnomalies = JannoChromosomalAnomalies T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoChromosomalAnomalies "Chromosomal_Anomalies")

-- | A datatype for the MT_Haplogroup .janno column
newtype JannoMTHaplogroup = JannoMTHaplogroup T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoMTHaplogroup "MT_Haplogroup")

-- | A datatype for the Y_Haplogroup .janno column
newtype JannoYHaplogroup = JannoYHaplogroup T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoYHaplogroup "Y_Haplogroup")

-- | A datatype for the Source_Material .janno column
data JannoSourceMaterial =
      MaterialPetrous
    | MaterialBone
    | MaterialTooth
    | MaterialHair
    | MaterialSoft
    | MaterialSediment
    | MaterialOther
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoSourceMaterial where
    make _ x
        | x == "petrous"  = pure MaterialPetrous
        | x == "bone"     = pure MaterialBone
        | x == "tooth"    = pure MaterialTooth
        | x == "hair"     = pure MaterialHair
        | x == "soft"     = pure MaterialSoft
        | x == "sediment" = pure MaterialSediment
        | x == "other"    = pure MaterialOther
        | otherwise       = fail $ "Source_Material is set to " ++ show x ++ ". " ++
                                   "That is not in the allowed set [petrous, bone, tooth, hair, \
                                   \soft, sediment, other]."
instance Suspicious JannoSourceMaterial where inspect _ = Nothing
instance Show JannoSourceMaterial where
    show MaterialPetrous  = "petrous"
    show MaterialBone     = "bone"
    show MaterialTooth    = "tooth"
    show MaterialHair     = "hair"
    show MaterialSoft     = "soft"
    show MaterialSediment = "sediment"
    show MaterialOther    = "other"
instance Csv.ToField JannoSourceMaterial where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoSourceMaterial where parseFieldVersioned pv = parseTypeCSV pv "Source_Material"

-- | A datatype for the Nr_Libraries .janno column
newtype JannoNrLibraries = JannoNrLibraries Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoNrLibraries where
    make _ x =
        case T.signed T.decimal x of
            Left e -> fail $ "Nr_Libraries can not be converted to Int because " ++ e
            Right (num, "") ->
                if num < 1
                then fail $ "Nr_Libraries " ++ show x ++ " lower than 1, which is impossible."
                else pure $ JannoNrLibraries num
            Right (_, rest) -> fail $ "Nr_Libraries can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoNrLibraries where inspect _ = Nothing
instance Show JannoNrLibraries where          show (JannoNrLibraries x) = show x
instance Csv.ToField JannoNrLibraries where   toField (JannoNrLibraries x) = Csv.toField x
instance FromFieldVersioned JannoNrLibraries where parseFieldVersioned pv = parseTypeCSV pv "Nr_Libraries"

-- | A datatype for the Library_Names .janno column
newtype JannoLibraryName = JannoLibraryName T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoLibraryName "Library_Names")

-- | A datatype for the Capture_Type .janno column
data JannoCaptureType =
      Shotgun
    | A1240K
    | ArborComplete
    | ArborPrimePlus
    | ArborAncestralPlus
    | TwistAncientDNA
    | WISC2013
    | OtherCapture
    | LegacyReferenceGenome -- was removed in Poseidon v3.0.0, kept here for compatibility
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoCaptureType where
    make pv x
        | x == "Shotgun"            = pure Shotgun
        | x == "1240K"              = pure A1240K
        | x == "ArborComplete"      = pure ArborComplete
        | x == "ArborPrimePlus"     = pure ArborPrimePlus
        | x == "ArborAncestralPlus" = pure ArborAncestralPlus
        | x == "TwistAncientDNA"    = pure TwistAncientDNA
        | x == "WISC2013"           = pure WISC2013
        | x == "OtherCapture"       = pure OtherCapture
        | x == "ReferenceGenome" && asVersion pv < makeVersion [3,0,0] = pure LegacyReferenceGenome
        | otherwise = fail $ "Capture_Type is set to " ++ show x ++ ". " ++
                        "That is not in the allowed set [Shotgun, 1240K, ArborComplete, \
                        \ArborPrimePlus, ArborAncestralPlus, TwistAncientDNA, WISC2013, \
                        \OtherCapture]. Note that ReferenceGenome was retired in Poseidon v3.0.0."

instance Suspicious JannoCaptureType where inspect _ = Nothing
instance Show JannoCaptureType where
    show Shotgun               = "Shotgun"
    show A1240K                = "1240K"
    show ArborComplete         = "ArborComplete"
    show ArborPrimePlus        = "ArborPrimePlus"
    show ArborAncestralPlus    = "ArborAncestralPlus"
    show TwistAncientDNA       = "TwistAncientDNA"
    show WISC2013              = "WISC2013"
    show OtherCapture          = "OtherCapture"
    show LegacyReferenceGenome = "ReferenceGenome"
instance Csv.ToField JannoCaptureType where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoCaptureType where parseFieldVersioned pv = parseTypeCSV pv "Capture_Type"

-- | A datatype for the UDG .janno column
data JannoUDG =
      Minus
    | Half
    | Plus
    | Mixed
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoUDG where
    make _ x
        | x == "minus" = pure Minus
        | x == "half"  = pure Half
        | x == "plus"  = pure Plus
        | x == "mixed" = pure Mixed
        | otherwise    = fail $ "UDG is set to " ++ show x ++ ". " ++
                                "That is not in the allowed set [minus, half, plus, mixed]."
instance Suspicious JannoUDG where inspect _ = Nothing
instance Show JannoUDG where
    show Minus = "minus"
    show Half  = "half"
    show Plus  = "plus"
    show Mixed = "mixed"
instance Csv.ToField JannoUDG where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoUDG where parseFieldVersioned pv = parseTypeCSV pv "UDG"

-- | A datatype for the Library_Built .janno column
data JannoLibraryBuilt =
      DS
    | SS
    | MixedSSDS
    | Other -- the "other" option is deprecated and should be removed at some point
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoLibraryBuilt where
    make _ x
        | x == "ds"    = pure DS
        | x == "ss"    = pure SS
        | x == "mixed" = pure MixedSSDS
        | x == "other" = pure Other
        | otherwise    = fail $ "Library_Built is set to " ++ show x ++ ". " ++
                                "That is not in the allowed set [ds, ss, mixed]."
instance Suspicious JannoLibraryBuilt where inspect _ = Nothing
instance Show JannoLibraryBuilt where
    show DS        = "ds"
    show SS        = "ss"
    show MixedSSDS = "mixed"
    show Other     = "other"
instance Csv.ToField JannoLibraryBuilt where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoLibraryBuilt where parseFieldVersioned pv = parseTypeCSV pv "Library_Built"

-- | A datatype for the Genotype_Ploidy .janno column
data JannoGenotypePloidy =
      Diploid
    | Haploid
    deriving (Eq, Ord, Generic, Enum, Bounded, NFData)

instance Makeable JannoGenotypePloidy where
    make _ x
        | x == "diploid" = pure Diploid
        | x == "haploid" = pure Haploid
        | otherwise      = fail $ "Genotype_Ploidy is set to " ++ show x ++ ". " ++
                                  "That is not in the allowed set [diploid, haploid]."
instance Suspicious JannoGenotypePloidy where inspect _ = Nothing
instance Show JannoGenotypePloidy where
    show Diploid = "diploid"
    show Haploid = "haploid"
instance Csv.ToField JannoGenotypePloidy where   toField x = Csv.toField $ show x
instance FromFieldVersioned JannoGenotypePloidy where parseFieldVersioned pv = parseTypeCSV pv "Genotype_Ploidy"

-- | A datatype for the Genotype_Ploidy .janno column
newtype JannoDataPreparationPipelineURL = JannoDataPreparationPipelineURL T.Text deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDataPreparationPipelineURL where
    make _ x
        | isURIReference (T.unpack x) = pure $ JannoDataPreparationPipelineURL x
        | otherwise                   = fail $ "Data_Preparation_Pipeline_URL " ++ show x ++ " is not a well structured URI."
instance Suspicious JannoDataPreparationPipelineURL where inspect _ = Nothing
instance Show JannoDataPreparationPipelineURL where          show (JannoDataPreparationPipelineURL x) = T.unpack x
instance Csv.ToField JannoDataPreparationPipelineURL where   toField (JannoDataPreparationPipelineURL x) = Csv.toField x
instance FromFieldVersioned JannoDataPreparationPipelineURL where parseFieldVersioned pv = parseTypeCSV pv "Data_Preparation_Pipeline_URL"

-- | A datatype for the Endogenous .janno column
newtype JannoEndogenous = JannoEndogenous Scientific deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoEndogenous where
    make pv x =
        case A.parseOnly parseScientific x of
            Left e -> fail $ "Endogenous can not be converted to decimal because " ++ e
            Right num ->
                if asVersion pv >= makeVersion [3,0,0]
                then do
                    if num >= 0 && num <= 1
                    then pure (JannoEndogenous num)
                    else fail $ "Endogenous " ++ show x ++ " not between 0 and 1."
                else do
                    if num >= 0 && num <= 100
                    then pure (JannoEndogenous $ num / 100) -- rescale to 0-1
                    else fail $ "Endogenous " ++ show x ++ " not between 0 and 100."
instance Suspicious JannoEndogenous where inspect _ = Nothing
instance Show JannoEndogenous where          show (JannoEndogenous x) = formatScientific Fixed Nothing x
instance Csv.ToField JannoEndogenous where   toField (JannoEndogenous x) = B.pack (formatScientific Fixed Nothing x)
instance FromFieldVersioned JannoEndogenous where parseFieldVersioned pv = parseTypeCSV pv "Endogenous"

-- | A datatype for the Nr_SNPs .janno column
newtype JannoNrSNPs = JannoNrSNPs Int deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoNrSNPs where
    make _ x =
        case T.signed T.decimal x of
            Left e -> fail $ "Nr_SNPs can not be converted to Int because " ++ e
            Right (num, "") ->
                if num < 0
                then fail $ "Nr_SNPs " ++ show x ++ " lower than 0, which is not meaningful."
                else pure $ JannoNrSNPs num
            Right (_, rest) -> fail $ "Nr_SNPs can not be converted to Int, because of a trailing " ++ show rest
instance Suspicious JannoNrSNPs where
    inspect (JannoNrSNPs x)
        | x == 0 = Just ["Nr_SNPs is set to 0, indicating no recorded SNPs in the genotype data."]
        | otherwise = Nothing
instance Show JannoNrSNPs where          show (JannoNrSNPs x) = show x
instance Csv.ToField JannoNrSNPs where   toField (JannoNrSNPs x) = Csv.toField x
instance FromFieldVersioned JannoNrSNPs where parseFieldVersioned pv = parseTypeCSV pv "Nr_SNPs"

-- | A datatype for the Coverage_on_Target_SNPs .janno column
newtype JannoCoverageOnTargets = JannoCoverageOnTargets Scientific deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoCoverageOnTargets where
    make _ x =
        case A.parseOnly parseScientific x of
            Left e -> fail $ "Coverage_on_Target_SNPs can not be converted to decimal because " ++ e
            Right num ->  pure (JannoCoverageOnTargets num)
instance Suspicious JannoCoverageOnTargets where inspect _ = Nothing
instance Show JannoCoverageOnTargets where          show (JannoCoverageOnTargets x) = formatScientific Fixed Nothing x
instance Csv.ToField JannoCoverageOnTargets where   toField (JannoCoverageOnTargets x) = B.pack (formatScientific Fixed Nothing x)
instance FromFieldVersioned JannoCoverageOnTargets where parseFieldVersioned pv = parseTypeCSV pv "Coverage_on_Target_SNPs"

-- | A datatype for the Damage .janno column
newtype JannoDamage = JannoDamage Scientific deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoDamage where
    make pv x =
        case A.parseOnly parseScientific x of
            Left e -> fail $ "Damage can not be converted to decimal because " ++ e
            Right num ->
                if asVersion pv >= makeVersion [3,0,0]
                then do
                    if num >= 0 && num <= 1
                    then pure (JannoDamage num)
                    else fail $ "Damage " ++ show x ++ " not between 0 and 1."
                else do
                    if num >= 0 && num <= 100
                    then pure (JannoDamage $ num / 100) -- rescale to 0-1
                    else fail $ "Damage " ++ show x ++ " not between 0 and 100."
instance Suspicious JannoDamage where inspect _ = Nothing
instance Show JannoDamage where          show (JannoDamage x) = formatScientific Fixed Nothing x
instance Csv.ToField JannoDamage where   toField (JannoDamage x) = B.pack (formatScientific Fixed Nothing x)
instance FromFieldVersioned JannoDamage where parseFieldVersioned pv = parseTypeCSV pv "Damage"

-- | A datatype for the Contamination .janno column
newtype JannoContamination = JannoContamination T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoContamination "Contamination")

-- | A datatype for the Contamination_Err .janno column
newtype JannoContaminationErr = JannoContaminationErr T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoContaminationErr "Contamination_Err")

-- | A datatype for the Contamination_Meas .janno column
newtype JannoContaminationMeas = JannoContaminationMeas T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoContaminationMeas "Contamination_Meas")

-- | A datatype for the Genetic_Source_Accession_IDs .janno column
newtype JannoGeneticSourceAccessionID = JannoGeneticSourceAccessionID AccessionID
    deriving (Eq, Ord, Generic, NFData)

instance Makeable JannoGeneticSourceAccessionID where
    make _ x = JannoGeneticSourceAccessionID <$> makeAccessionID x
instance Suspicious JannoGeneticSourceAccessionID where inspect _ = Nothing
instance Show JannoGeneticSourceAccessionID where
    show (JannoGeneticSourceAccessionID x) = show x
instance Csv.ToField JannoGeneticSourceAccessionID where   toField x  = Csv.toField $ show x
instance FromFieldVersioned JannoGeneticSourceAccessionID where parseFieldVersioned pv = parseTypeCSV pv "Genetic_Source_Accession_IDs"

-- | A datatype for the Primary_Contact .janno column
newtype JannoPrimaryContact = JannoPrimaryContact T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoPrimaryContact "Primary_Contact")

-- | A datatype for the Publication .janno column
newtype JannoPublication = JannoPublication T.Text deriving (Eq, Ord, Generic, NFData)
$(makeInstances ''JannoPublication "Publication")

-- | A datatype for the Note .janno column
newtype JannoComment = JannoComment T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoComment "Note")

-- | A datatype for the Keywords .janno column
newtype JannoKeyword = JannoKeyword T.Text deriving (Eq, Generic, NFData)
$(makeInstances ''JannoKeyword "Keywords")
