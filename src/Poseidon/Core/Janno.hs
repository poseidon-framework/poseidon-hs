{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- the following ones are necessary for the generics-sop magic (deriveGeneric)
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE TemplateHaskell     #-}
{-# LANGUAGE TypeFamilies        #-}

module Poseidon.Core.Janno (
    JannoRow(..),
    writeJannoFile,
    writeJannoFileWithoutEmptyCols,
    readJannoFile,
    createMinimalJanno,
    createMinimalSample,
    jannoHeader,
    jannoHeaderString,
    mainJannoColumns,
    JannoRows (..),
    jannoRows2EigenstratIndEntries,
    makeJannoHeader,
    parseJannoRowFromNamedRecord
) where

import           Poseidon.Core.ColumnTypesJanno
import           Poseidon.Core.ColumnTypesUtils
import           Poseidon.Core.PoseidonVersion
import           Poseidon.Core.Utils

import           Control.Exception                    (evaluate, throwIO)
import           Control.Monad                        (unless, when)
import qualified Control.Monad                        as OP
import qualified Control.Monad.Except                 as E
import           Control.Monad.IO.Class               (liftIO)
import qualified Control.Monad.Writer                 as W
import           Data.Bifunctor                       (second)
import qualified Data.ByteString                      as B
import qualified Data.ByteString.Char8                as Bchs
import qualified Data.ByteString.Lazy.Char8           as Bch
import qualified Data.Csv                             as Csv
import           Data.Either                          (lefts, rights)
import qualified Data.HashMap.Strict                  as HM
import           Data.List                            (elemIndex, foldl',
                                                       insertBy, intercalate,
                                                       nub, sort, transpose,
                                                       (\\))
import           Data.Maybe                           (catMaybes, fromJust)
import qualified Data.Vector                          as V
import           Data.Version                         (makeVersion)
import           Generics.SOP.TH                      (deriveGeneric)
import           GHC.Generics                         (Generic)
import           Options.Applicative.Help.Levenshtein (editDistance)
import           SequenceFormats.Eigenstrat           (EigenstratIndEntry (..))
import qualified Text.Parsec                          as P

-- | A  data type to represent a janno file
newtype JannoRows = JannoRows {getJannoRows :: [JannoRow]}
    deriving (Show, Eq, Generic)

instance Semigroup JannoRows where
    (JannoRows j1) <> (JannoRows j2) = JannoRows $ j1 `combineTwoJannos` j2
        where
        combineTwoJannos :: [JannoRow] -> [JannoRow] -> [JannoRow]
        combineTwoJannos janno1 janno2 =
            let simpleJannoSum = janno1 ++ janno2
                toAddSchema = V.fromList (sort (HM.keys (HM.unions (map (getCsvNR . jAdditionalColumns) simpleJannoSum))))
                toAddEmptyCols = HM.fromList (map (\k -> (k, "n/a")) (V.toList toAddSchema))
            in map (addEmptyAddColsToJannoRow toAddSchema toAddEmptyCols) simpleJannoSum
        addEmptyAddColsToJannoRow :: V.Vector Bchs.ByteString -> Csv.NamedRecord -> JannoRow -> JannoRow
        addEmptyAddColsToJannoRow toAddSchema toAdd x =
            x { jAdditionalColumns = compactWithSchema toAddSchema (fillAddCols toAdd (getCsvNR $ jAdditionalColumns x)) }
        fillAddCols :: Csv.NamedRecord -> Csv.NamedRecord -> Csv.NamedRecord
        fillAddCols toAdd cur = HM.union cur (toAdd `HM.difference` cur)

instance Monoid JannoRows where
    mempty = JannoRows []
    mconcat = foldl' mappend mempty

-- | A data type to represent a sample/janno file row
-- See https://github.com/poseidon-framework/poseidon2-schema/blob/master/janno_columns.tsv
-- for more details
data JannoRow = JannoRow
    { jPoseidonID                 :: PoseidonID
    , jGeneticSex                 :: GeneticSex
    , jGroupName                  :: ListColumn GroupName
    , jIndividualID               :: Maybe JannoIndividualID
    , jSpecies                    :: Maybe JannoSpecies
    , jAlternativeIDs             :: Maybe (ListColumn JannoAlternativeID)
    , jAlternativeIDsContext      :: Maybe (ListColumn JannoAlternativeIDContext)
    , jRelationTo                 :: Maybe (ListColumn JannoRelationTo)
    , jRelationDegree             :: Maybe (ListColumn JannoRelationDegree)
    , jRelationType               :: Maybe (ListColumn JannoRelationType)
    , jCollectionID               :: Maybe (ListColumn JannoCollectionID)
    , jCustodianInstitution       :: Maybe (ListColumn JannoCustodianInstitution)
    , jCulturalEra                :: Maybe (ListColumn JannoCulturalEra)
    , jCulturalEraURL             :: Maybe (ListColumn JannoCulturalEraURL)
    , jArchaeologicalCulture      :: Maybe (ListColumn JannoArchaeologicalCulture)
    , jArchaeologicalCultureURL   :: Maybe (ListColumn JannoArchaeologicalCultureURL)
    , jCountry                    :: Maybe JannoCountry
    , jCountryISO                 :: Maybe JannoCountryISO
    , jLocation                   :: Maybe JannoLocation
    , jSite                       :: Maybe JannoSite
    , jLatitude                   :: Maybe JannoLatitude
    , jLongitude                  :: Maybe JannoLongitude
    , jDateType                   :: Maybe JannoDateType
    , jDateC14Labnr               :: Maybe (ListColumn JannoDateC14Labnr)
    , jDateC14UncalBP             :: Maybe (ListColumn JannoDateC14UncalBP)
    , jDateC14UncalBPErr          :: Maybe (ListColumn JannoDateC14UncalBPErr)
    , jDateBCADStart              :: Maybe JannoDateBCADStart
    , jDateBCADMedian             :: Maybe JannoDateBCADMedian
    , jDateBCADStop               :: Maybe JannoDateBCADStop
    , jChromosomalAnomalies       :: Maybe (ListColumn JannoChromosomalAnomalies)
    , jMTHaplogroup               :: Maybe JannoMTHaplogroup
    , jYHaplogroup                :: Maybe JannoYHaplogroup
    , jSourceMaterial             :: Maybe (ListColumn JannoSourceMaterial)
    , jNrLibraries                :: Maybe JannoNrLibraries
    , jLibraryNames               :: Maybe (ListColumn JannoLibraryName)
    , jCaptureType                :: Maybe (ListColumn JannoCaptureType)
    , jUDG                        :: Maybe JannoUDG
    , jLibraryBuilt               :: Maybe JannoLibraryBuilt
    , jGenotypePloidy             :: Maybe JannoGenotypePloidy
    , jDataPreparationPipelineURL :: Maybe JannoDataPreparationPipelineURL
    , jEndogenous                 :: Maybe JannoEndogenous
    , jNrSNPs                     :: Maybe JannoNrSNPs
    , jCoverageOnTargets          :: Maybe JannoCoverageOnTargets
    , jDamage                     :: Maybe (ListColumn JannoDamage)
    , jContamination              :: Maybe (ListColumn JannoContamination)
    , jContaminationErr           :: Maybe (ListColumn JannoContaminationErr)
    , jContaminationMeas          :: Maybe (ListColumn JannoContaminationMeas)
    , jGeneticSourceAccessionIDs  :: Maybe (ListColumn JannoGeneticSourceAccessionID)
    , jPrimaryContact             :: Maybe JannoPrimaryContact
    , jPublication                :: Maybe (ListColumn JannoPublication)
    , jComments                   :: Maybe JannoComment
    , jKeywords                   :: Maybe (ListColumn JannoKeyword)
    , jAdditionalColumns          :: CsvNamedRecord
    }
    deriving (Show, Eq, Generic)

-- deriving with TemplateHaskell necessary for the generics magic in the Survey module
deriveGeneric ''JannoRow

-- This header also defines the output column order when writing to csv!
jannoHeader :: [Bchs.ByteString]
jannoHeader = [
      "Poseidon_ID"
    , "Genetic_Sex"
    , "Group_Name"
    , "Individual_ID"
    , "Species"
    , "Alternative_IDs", "Alternative_IDs_Context"
    , "Relation_To", "Relation_Degree", "Relation_Type"
    , "Collection_ID", "Custodian_Institution"
    , "Cultural_Era", "Cultural_Era_URL", "Archaeological_Culture", "Archaeological_Culture_URL"
    , "Country", "Country_ISO"
    , "Location", "Site", "Latitude", "Longitude"
    , "Date_Type"
    , "Date_C14_Labnr", "Date_C14_Uncal_BP", "Date_C14_Uncal_BP_Err"
    , "Date_BC_AD_Start", "Date_BC_AD_Median", "Date_BC_AD_Stop"
    , "Chromosomal_Anomalies"
    , "MT_Haplogroup", "Y_Haplogroup"
    , "Source_Material"
    , "Nr_Libraries", "Library_Names"
    , "Capture_Type", "UDG", "Library_Built", "Genotype_Ploidy"
    , "Data_Preparation_Pipeline_URL"
    , "Endogenous", "Nr_SNPs", "Coverage_on_Target_SNPs", "Damage"
    , "Contamination", "Contamination_Err", "Contamination_Meas"
    , "Genetic_Source_Accession_IDs"
    , "Primary_Contact"
    , "Publication"
    , "Note"
    , "Keywords"
    ]

instance Csv.DefaultOrdered JannoRow where
    headerOrder _ = Csv.header jannoHeader

jannoHeaderString :: [String]
jannoHeaderString = map Bchs.unpack jannoHeader

mainJannoColumns :: [Bchs.ByteString]
mainJannoColumns =  ["Poseidon_ID", "Genetic_Sex", "Group_Name"]

-- This hashmap represents an empty janno file with all normal, specified columns
jannoRefHashMap :: HM.HashMap Bchs.ByteString ()
jannoRefHashMap = HM.fromList $ map (\x -> (x, ())) jannoHeader

-- instance Csv.FromNamedRecord JannoRow where
--     parseNamedRecord m = JannoRow
parseJannoRowFromNamedRecord :: PoseidonVersion -> [Bchs.ByteString] -> V.Vector Bchs.ByteString -> Csv.NamedRecord -> Csv.Parser JannoRow
parseJannoRowFromNamedRecord pv mandatory addSchema m = do
    mapM_ (checkMandatory m) mandatory
    JannoRow
        <$> filterLookup         pv m "Poseidon_ID"
        <*> filterLookup         pv m "Genetic_Sex"
        <*> filterLookup         pv m "Group_Name"
        <*> filterLookupOptional pv m "Individual_ID"
        <*> filterLookupOptional pv m "Species"
        <*> filterLookupOptional pv m "Alternative_IDs"
        <*> filterLookupOptional pv m "Alternative_IDs_Context"
        <*> filterLookupOptional pv m "Relation_To"
        <*> filterLookupOptional pv m "Relation_Degree"
        <*> filterLookupOptional pv m "Relation_Type"
        <*> filterLookupOptional pv m "Collection_ID"
        <*> filterLookupOptional pv m "Custodian_Institution"
        <*> filterLookupOptional pv m "Cultural_Era"
        <*> filterLookupOptional pv m "Cultural_Era_URL"
        <*> filterLookupOptional pv m "Archaeological_Culture"
        <*> filterLookupOptional pv m "Archaeological_Culture_URL"
        <*> filterLookupOptional pv m "Country"
        <*> filterLookupOptional pv m "Country_ISO"
        <*> filterLookupOptional pv m "Location"
        <*> filterLookupOptional pv m "Site"
        <*> filterLookupOptional pv m "Latitude"
        <*> filterLookupOptional pv m "Longitude"
        <*> filterLookupOptional pv m "Date_Type"
        <*> filterLookupOptional pv m "Date_C14_Labnr"
        <*> filterLookupOptional pv m "Date_C14_Uncal_BP"
        <*> filterLookupOptional pv m "Date_C14_Uncal_BP_Err"
        <*> filterLookupOptional pv m "Date_BC_AD_Start"
        <*> filterLookupOptional pv m "Date_BC_AD_Median"
        <*> filterLookupOptional pv m "Date_BC_AD_Stop"
        <*> filterLookupOptional pv m "Chromosomal_Anomalies"
        <*> filterLookupOptional pv m "MT_Haplogroup"
        <*> filterLookupOptional pv m "Y_Haplogroup"
        <*> filterLookupOptional pv m "Source_Material"
        <*> filterLookupOptional pv m "Nr_Libraries"
        <*> filterLookupOptional pv m "Library_Names"
        <*> filterLookupOptional pv m "Capture_Type"
        <*> filterLookupOptional pv m "UDG"
        <*> filterLookupOptional pv m "Library_Built"
        <*> filterLookupOptional pv m "Genotype_Ploidy"
        <*> filterLookupOptional pv m "Data_Preparation_Pipeline_URL"
        <*> filterLookupOptional pv m "Endogenous"
        <*> filterLookupOptional pv m "Nr_SNPs"
        <*> filterLookupOptional pv m "Coverage_on_Target_SNPs"
        <*> filterLookupOptional pv m "Damage"
        <*> filterLookupOptional pv m "Contamination"
        <*> filterLookupOptional pv m "Contamination_Err"
        <*> filterLookupOptional pv m "Contamination_Meas"
        <*> filterLookupOptional pv m "Genetic_Source_Accession_IDs"
        <*> filterLookupOptional pv m "Primary_Contact"
        <*> filterLookupOptional pv m "Publication"
        <*> filterLookupOptional pv m "Note"
        <*> filterLookupOptional pv m "Keywords"
        -- beyond that read everything that is not in the set of defined variables
        -- as a separate hashmap
        <*> pure (compactWithSchema addSchema (m `HM.difference` jannoRefHashMap))

instance Csv.ToNamedRecord JannoRow where
    toNamedRecord j = explicitNA $ Csv.namedRecord [
          "Poseidon_ID"                     Csv..= jPoseidonID j
        , "Genetic_Sex"                     Csv..= jGeneticSex j
        , "Group_Name"                      Csv..= jGroupName j
        , "Individual_ID"                   Csv..= jIndividualID j
        , "Species"                         Csv..= jSpecies j
        , "Alternative_IDs"                 Csv..= jAlternativeIDs j
        , "Alternative_IDs_Context"         Csv..= jAlternativeIDsContext j
        , "Relation_To"                     Csv..= jRelationTo j
        , "Relation_Degree"                 Csv..= jRelationDegree j
        , "Relation_Type"                   Csv..= jRelationType j
        , "Collection_ID"                   Csv..= jCollectionID j
        , "Custodian_Institution"           Csv..= jCustodianInstitution j
        , "Cultural_Era"                    Csv..= jCulturalEra j
        , "Cultural_Era_URL"                Csv..= jCulturalEraURL j
        , "Archaeological_Culture"          Csv..= jArchaeologicalCulture j
        , "Archaeological_Culture_URL"      Csv..= jArchaeologicalCultureURL j
        , "Country"                         Csv..= jCountry j
        , "Country_ISO"                     Csv..= jCountryISO j
        , "Location"                        Csv..= jLocation j
        , "Site"                            Csv..= jSite j
        , "Latitude"                        Csv..= jLatitude j
        , "Longitude"                       Csv..= jLongitude j
        , "Date_Type"                       Csv..= jDateType j
        , "Date_C14_Labnr"                  Csv..= jDateC14Labnr j
        , "Date_C14_Uncal_BP"               Csv..= jDateC14UncalBP j
        , "Date_C14_Uncal_BP_Err"           Csv..= jDateC14UncalBPErr j
        , "Date_BC_AD_Start"                Csv..= jDateBCADStart j
        , "Date_BC_AD_Median"               Csv..= jDateBCADMedian j
        , "Date_BC_AD_Stop"                 Csv..= jDateBCADStop j
        , "Chromosomal_Anomalies"           Csv..= jChromosomalAnomalies j
        , "MT_Haplogroup"                   Csv..= jMTHaplogroup j
        , "Y_Haplogroup"                    Csv..= jYHaplogroup j
        , "Source_Material"                 Csv..= jSourceMaterial j
        , "Nr_Libraries"                    Csv..= jNrLibraries j
        , "Library_Names"                   Csv..= jLibraryNames j
        , "Capture_Type"                    Csv..= jCaptureType j
        , "UDG"                             Csv..= jUDG j
        , "Library_Built"                   Csv..= jLibraryBuilt j
        , "Genotype_Ploidy"                 Csv..= jGenotypePloidy j
        , "Data_Preparation_Pipeline_URL"   Csv..= jDataPreparationPipelineURL j
        , "Endogenous"                      Csv..= jEndogenous j
        , "Nr_SNPs"                         Csv..= jNrSNPs j
        , "Coverage_on_Target_SNPs"         Csv..= jCoverageOnTargets j
        , "Damage"                          Csv..= jDamage j
        , "Contamination"                   Csv..= jContamination j
        , "Contamination_Err"               Csv..= jContaminationErr j
        , "Contamination_Meas"              Csv..= jContaminationMeas j
        , "Genetic_Source_Accession_IDs"    Csv..= jGeneticSourceAccessionIDs j
        , "Primary_Contact"                 Csv..= jPrimaryContact j
        , "Publication"                     Csv..= jPublication j
        , "Note"                            Csv..= jComments j
        , "Keywords"                        Csv..= jKeywords j
        -- beyond that add what is in the hashmap of additional columns
        ] `HM.union` (getCsvNR $ jAdditionalColumns j)

-- | A function to create empty janno rows for a set of individuals
createMinimalJanno :: [EigenstratIndEntry] -> JannoRows
createMinimalJanno [] = mempty
createMinimalJanno xs = JannoRows $ map createMinimalSample xs

-- | A function to create an empty janno row for an individual
createMinimalSample :: EigenstratIndEntry -> JannoRow
createMinimalSample (EigenstratIndEntry id_ sex pop) =
    JannoRow {
          jPoseidonID                   = PoseidonID id_
        , jGeneticSex                   = GeneticSex sex
        , jGroupName                    = ListColumn [GroupName pop]
        , jIndividualID                 = Nothing
        , jSpecies                      = Nothing
        , jAlternativeIDs               = Nothing
        , jAlternativeIDsContext        = Nothing
        , jRelationTo                   = Nothing
        , jRelationDegree               = Nothing
        , jRelationType                 = Nothing
        , jCollectionID                 = Nothing
        , jCustodianInstitution         = Nothing
        , jCulturalEra                  = Nothing
        , jCulturalEraURL               = Nothing
        , jArchaeologicalCulture        = Nothing
        , jArchaeologicalCultureURL     = Nothing
        , jCountry                      = Nothing
        , jCountryISO                   = Nothing
        , jLocation                     = Nothing
        , jSite                         = Nothing
        , jLatitude                     = Nothing
        , jLongitude                    = Nothing
        , jDateType                     = Nothing
        , jDateC14Labnr                 = Nothing
        , jDateC14UncalBP               = Nothing
        , jDateC14UncalBPErr            = Nothing
        , jDateBCADStart                = Nothing
        , jDateBCADMedian               = Nothing
        , jDateBCADStop                 = Nothing
        , jChromosomalAnomalies         = Nothing
        , jMTHaplogroup                 = Nothing
        , jYHaplogroup                  = Nothing
        , jSourceMaterial               = Nothing
        , jNrLibraries                  = Nothing
        , jLibraryNames                 = Nothing
        , jCaptureType                  = Nothing
        , jUDG                          = Nothing
        , jLibraryBuilt                 = Nothing
        , jGenotypePloidy               = Nothing
        , jDataPreparationPipelineURL   = Nothing
        , jEndogenous                   = Nothing
        , jNrSNPs                       = Nothing
        , jCoverageOnTargets            = Nothing
        , jDamage                       = Nothing
        , jContamination                = Nothing
        , jContaminationErr             = Nothing
        , jContaminationMeas            = Nothing
        , jGeneticSourceAccessionIDs    = Nothing
        , jPrimaryContact               = Nothing
        , jPublication                  = Nothing
        , jComments                     = Nothing
        , jKeywords                     = Nothing
        -- additional, non-specified columns
        , jAdditionalColumns            = mkCsvNamedRecord $ HM.fromList [
              ("Relation_Note","n/a")
            , ("Date_Note","n/a")
            , ("Chromosomal_Anomalies_Note","n/a")
            , ("Source_Material_Note","n/a")
            , ("Contamination_Note","n/a")
            ]
    }

-- Janno file writing

makeJannoHeader :: JannoRows -> Csv.Header
makeJannoHeader (JannoRows rows) =
    let addCols = sort . HM.keys . HM.unions . map (getCsvNR . jAdditionalColumns) $ rows
        nonNoteAddCols = filter (\x -> Bchs.takeWhileEnd (/= '_') x /= "Note") addCols
        noteAddCols = filter (\x -> Bchs.takeWhileEnd (/= '_') x == "Note") addCols
        allNoneNoteCols = jannoHeader ++ nonNoteAddCols
    in V.fromList $ weave noteAddCols allNoneNoteCols
    where
        weave :: [Bchs.ByteString] -> [Bchs.ByteString] -> [Bchs.ByteString]
        weave inserts = reverse . insertByMulti findSpot inserts . reverse
        -- reverse, because Note columns should be at the end of column groups (e.g. Date_*)
        insertByMulti :: (a -> a -> Ordering) -> [a] -> [a] -> [a]
        insertByMulti _ [] xs       = xs
        insertByMulti f (i:rest) xs = insertBy f i (insertByMulti f rest xs)
        findSpot :: Bchs.ByteString -> Bchs.ByteString -> Ordering
        findSpot i x
            | removeSuffix i == x = LT
            | removeSuffix x == x = GT
            | otherwise = findSpot i (removeSuffix x)
        removeSuffix :: Bchs.ByteString -> Bchs.ByteString
        removeSuffix = Bchs.dropEnd 1 . Bchs.dropWhileEnd (/= '_')

writeJannoFile :: FilePath -> Csv.Header -> JannoRows -> IO ()
writeJannoFile path header (JannoRows rows) = do
    let jannoAsBytestring = Csv.encodeByNameWith encodingOptions header rows
    Bch.writeFile path jannoAsBytestring

writeJannoFileWithoutEmptyCols :: FilePath -> Csv.Header -> JannoRows -> IO ()
writeJannoFileWithoutEmptyCols path header (JannoRows rows) = do
    let jannoAsBytestring = Csv.encodeByNameWith encodingOptions header rows
    case Csv.decodeWith decodingOptions Csv.NoHeader jannoAsBytestring :: Either String (V.Vector Csv.Record) of
        Left err -> error $ "internal error, please report: " <> err
        Right x -> do
            let janno = V.toList $ V.map V.toList x
                jannoTransposed = transpose janno
                jannoTransposedFiltered = filter (any (/= "n/a") . tail) jannoTransposed
                jannoBackTransposed = transpose jannoTransposedFiltered
                encoded = Csv.encodeWith encodingOptions (map V.fromList jannoBackTransposed)
            Bch.writeFile path encoded

-- | A function to load one janno file
readJannoFile :: PoseidonVersion -> [Bchs.ByteString] -> FilePath -> PoseidonIO ([B.ByteString], JannoRows)
readJannoFile pv mandatoryCols jannoPath = do
    logDebug $ "Reading: " ++ jannoPath
    jannoFile <- liftIO $ Bch.readFile jannoPath
    let jannoFileRows = Bch.lines jannoFile
    when (length jannoFileRows < 2) $ liftIO $ throwIO $ PoseidonFileConsistencyException jannoPath "File has less than two lines"
    logDebug $ show (length jannoFileRows - 1) ++ " samples in this file"
    -- tupel with row number and row bytestring
    let jannoFileRowsWithNumber = zip [1..(length jannoFileRows)] jannoFileRows
    -- filter out empty lines
        jannoFileRowsWithNumberFiltered = filter (\(_, y) -> y /= Bch.empty) jannoFileRowsWithNumber
    -- create header + individual line combination
        headerOnlyPotentiallyWithQuotes = snd $ head jannoFileRowsWithNumberFiltered
        -- removing the quotes like this might cause issues in edge cases
        -- removing '\r' as well keeps the column names consistent with cassava's
        -- parsed keys for files with Windows (CRLF) line endings
        headerOnly = Bch.filter (\c -> c /= '"' && c /= '\r') headerOnlyPotentiallyWithQuotes
        rowsOnly = tail jannoFileRowsWithNumberFiltered
        jannoFileRowsWithHeader = map (second (\x -> headerOnly <> "\n" <> x)) rowsOnly
    -- report missing or additional columns
    let jannoColNames = map Bch.toStrict (Bch.split '\t' headerOnly)
        missing_columns = map Bchs.unpack $ jannoHeader \\ jannoColNames
        additional_columns = map Bchs.unpack $ jannoColNames \\ jannoHeader
        -- shared schema of additional columns, passed to every row
        addSchema = V.fromList (sort (nub jannoColNames \\ jannoHeader))
    --unless (null missing_columns) $ do
    --    logDebug ("Missing standard columns: " ++ intercalate ", " missing_columns)
    unless (null additional_columns) $ do
        logDebug ("Additional columns: " ++
        -- for each additional column a standard column is suggested: "Countro (Country?)"
            intercalate ", " (zipWith (\x y -> x ++ " (" ++ y ++ "?)")
            additional_columns (findSimilarNames missing_columns additional_columns)))
    -- report outdated columns
    OP.when ((asVersion pv >= makeVersion [3,0,0]) && "Source_Tissue" `elem` jannoColNames) $
        logWarning $ ("Outdated .janno column in " ++
                      jannoPath ++
                      ": The Source_Tissue column was replaced by Source_Material in Poseidon v3.0.0.")
    -- load janno by rows
    jannoRepresentation <- mapM (readJannoFileRow pv mandatoryCols addSchema jannoPath) jannoFileRowsWithHeader
    -- error case management
    if not (null (lefts jannoRepresentation))
    then do
        mapM_ (logError . renderPoseidonException) $ take 5 $ lefts jannoRepresentation
        liftIO $ throwIO $ PoseidonFileConsistencyException jannoPath "Broken lines."
    else do
        let consistentJanno = checkJannoConsistency jannoPath $ JannoRows $ rights jannoRepresentation
        case consistentJanno of
            Left e -> do liftIO $ throwIO e
            Right x -> do
                -- putStrLn ""
                -- putStrLn $ show $ map jSourceTissue x
                -- putStrLn $ show $ map jLongitude x
                -- putStrLn $ show $ map jUDG x
                return (jannoColNames, x)

findSimilarNames :: [String] -> [String] -> [String]
findSimilarNames reference = map (findSimilar reference)
    where
        findSimilar ::  [String] -> String -> String
        findSimilar [] _  = []
        findSimilar ref x =
            let dists = map (\y -> x `editDistance` y) ref
            in ref !! fromJust (elemIndex (minimum dists) dists)

-- | A function to load one row of a janno file
readJannoFileRow :: PoseidonVersion
                 -> [Bchs.ByteString]
                 -> V.Vector Bchs.ByteString
                 -> FilePath
                 -> (Int, Bch.ByteString)
                 -> PoseidonIO (Either PoseidonException JannoRow)
readJannoFileRow pv mandatoryCols addSchema jannoPath (lineNumber, row) = do
    let decoded = Csv.decodeByNameWithP (parseJannoRowFromNamedRecord pv mandatoryCols addSchema) decodingOptions row
        simplifiedDecoded = (\(_,rs) -> V.head rs) <$> decoded
    case simplifiedDecoded of
        Left e -> do
            let betterError = case P.parse parseCsvParseError "" e of
                    Left _       -> removeUselessSuffix e
                    Right result -> renderCsvParseError result
            return $ Left $ PoseidonFileRowException jannoPath (show lineNumber) betterError
        Right jannoRow -> do
            -- cell-wise checks
            let inspectRes = concat $ catMaybes $ inspectEachField jannoRow
            OP.unless (null inspectRes) $ do
                logWarning $ "Value anomaly in " ++ jannoPath ++ " in line " ++ renderLocation ++ ": "
                mapM_ logWarning inspectRes
            -- cross-column checks
            let (errOrJannoRow, warnings) = W.runWriter (E.runExceptT (checkJannoRowConsistency pv jannoRow))
            mapM_ (logWarning . renderWarning) warnings
             -- return result
            case errOrJannoRow of
                Left e  -> return $ Left $ PoseidonFileRowException jannoPath renderLocation e
                Right r -> do
                    -- force all record fields so the per-row cassava NamedRecord machinery is released
                    liftIO $ evaluate (forceJannoRow r)
                    return $ Right r
            where
                renderWarning :: String -> String
                renderWarning e = "Cross-column anomaly in " ++ jannoPath ++ " " ++
                                  "in line " ++ renderLocation ++ ": " ++ e
                renderLocation :: String
                renderLocation =  show lineNumber ++ " (Poseidon_ID: " ++ show (jPoseidonID jannoRow) ++ ")"

-- | Force a parsed 'JannoRow' to evaluated form.
--
-- The cassava 'Csv.NamedRecord' parser used in 'readJannoFileRow' builds a
-- 'JannoRow' whose fields are lazy thunks that each capture the whole per-row
-- 'Csv.NamedRecord' (header keys, raw cell 'ByteString's and hash map nodes).
-- As long as any of these fields stays unevaluated, the per-row NamedRecord
-- machinery stays in memory (~10 KB per row for wide files), which dominates
-- the memory footprint when many rows are kept alive (e.g. in the poseidon
-- server). Evaluating every field here allows the NamedRecord to be garbage
-- collected right after reading.
forceJannoRow :: JannoRow -> ()
forceJannoRow x = x `seq`
    jPoseidonID x `seq`
    jGeneticSex x `seq`
    forceAllElems (getListColumn (jGroupName x)) `seq`
    forceEvalMaybe (jIndividualID x) `seq`
    forceEvalMaybe (jSpecies x) `seq`
    forceEvalMaybeList (jAlternativeIDs x) `seq`
    forceEvalMaybeList (jAlternativeIDsContext x) `seq`
    forceEvalMaybeList (jRelationTo x) `seq`
    forceEvalMaybeList (jRelationDegree x) `seq`
    forceEvalMaybeList (jRelationType x) `seq`
    forceEvalMaybeList (jCollectionID x) `seq`
    forceEvalMaybeList (jCustodianInstitution x) `seq`
    forceEvalMaybeList (jCulturalEra x) `seq`
    forceEvalMaybeList (jCulturalEraURL x) `seq`
    forceEvalMaybeList (jArchaeologicalCulture x) `seq`
    forceEvalMaybeList (jArchaeologicalCultureURL x) `seq`
    forceEvalMaybe (jCountry x) `seq`
    forceEvalMaybe (jCountryISO x) `seq`
    forceEvalMaybe (jLocation x) `seq`
    forceEvalMaybe (jSite x) `seq`
    forceEvalMaybe (jLatitude x) `seq`
    forceEvalMaybe (jLongitude x) `seq`
    forceEvalMaybe (jDateType x) `seq`
    forceEvalMaybeList (jDateC14Labnr x) `seq`
    forceEvalMaybeList (jDateC14UncalBP x) `seq`
    forceEvalMaybeList (jDateC14UncalBPErr x) `seq`
    forceEvalMaybe (jDateBCADStart x) `seq`
    forceEvalMaybe (jDateBCADMedian x) `seq`
    forceEvalMaybe (jDateBCADStop x) `seq`
    forceEvalMaybeList (jChromosomalAnomalies x) `seq`
    forceEvalMaybe (jMTHaplogroup x) `seq`
    forceEvalMaybe (jYHaplogroup x) `seq`
    forceEvalMaybeList (jSourceMaterial x) `seq`
    forceEvalMaybe (jNrLibraries x) `seq`
    forceEvalMaybeList (jLibraryNames x) `seq`
    forceEvalMaybeList (jCaptureType x) `seq`
    forceEvalMaybe (jUDG x) `seq`
    forceEvalMaybe (jLibraryBuilt x) `seq`
    forceEvalMaybe (jGenotypePloidy x) `seq`
    forceEvalMaybe (jDataPreparationPipelineURL x) `seq`
    forceEvalMaybe (jEndogenous x) `seq`
    forceEvalMaybe (jNrSNPs x) `seq`
    forceEvalMaybe (jCoverageOnTargets x) `seq`
    forceEvalMaybeList (jDamage x) `seq`
    forceEvalMaybeList (jContamination x) `seq`
    forceEvalMaybeList (jContaminationErr x) `seq`
    forceEvalMaybeList (jContaminationMeas x) `seq`
    forceEvalMaybeList (jGeneticSourceAccessionIDs x) `seq`
    forceEvalMaybe (jPrimaryContact x) `seq`
    forceEvalMaybeList (jPublication x) `seq`
    forceEvalMaybe (jComments x) `seq`
    forceEvalMaybeList (jKeywords x) `seq`
    forceCsvNR (jAdditionalColumns x)
  where
    forceEvalMaybe :: Maybe a -> ()
    forceEvalMaybe Nothing  = ()
    forceEvalMaybe (Just v) = v `seq` ()
    forceEvalMaybeList :: Maybe (ListColumn a) -> ()
    forceEvalMaybeList Nothing               = ()
    forceEvalMaybeList (Just (ListColumn l)) = forceAllElems l
    forceAllElems :: [a] -> ()
    forceAllElems = foldr (\v vs -> v `seq` vs) ()

-- Global .janno consistency checks

checkJannoConsistency :: FilePath -> JannoRows -> Either PoseidonException JannoRows
checkJannoConsistency jannoPath xs
    | not $ checkIndividualUnique xs = Left $ PoseidonFileConsistencyException jannoPath
        "The Poseidon_IDs are not unique"
    | otherwise = Right xs

checkIndividualUnique :: JannoRows -> Bool
checkIndividualUnique (JannoRows rows) = length rows == length (nub $ map jPoseidonID rows)

-- Row-wise .janno consistency checks

checkJannoRowConsistency :: PoseidonVersion -> JannoRow -> RowLog JannoRow
checkJannoRowConsistency pv x =
    return x
    >>= checkMandatoryStringNotEmpty
    >>= (if asVersion pv >= makeVersion [3,0,0] then checkAlternativeIDsConsistent else return)
    >>= checkC14ColsConsistent
    >>= checkContamColsConsistent
    >>= checkRelationColsConsistent
    >>= (if asVersion pv >= makeVersion [3,0,0] then checkCulturalEraConsistent else return)
    >>= (if asVersion pv >= makeVersion [3,0,0] then checkArchaeologicalCultureConsistent else return)

checkMandatoryStringNotEmpty :: JannoRow -> RowLog JannoRow
checkMandatoryStringNotEmpty x =
    let notEmpty = (not . Bchs.null . unPoseidonID . jPoseidonID $ x) &&
                   (not . null . getListColumn . jGroupName $ x) &&
                   (not . null . show . head . getListColumn . jGroupName $ x)
    in case notEmpty of
        False -> E.throwError "Poseidon_ID or Group_Name are empty"
        True  -> return x

checkAlternativeIDsConsistent :: JannoRow -> RowLog JannoRow
checkAlternativeIDsConsistent x =
    let lAlternativeIDs = getCellLength $ jAlternativeIDs x
        lAlternativeIDsContext = getCellLength $ jAlternativeIDsContext x
        anyAlts = lAlternativeIDs > 0
        anyContext = lAlternativeIDsContext > 0
        allSameLength = allEqual [lAlternativeIDs, lAlternativeIDsContext]
    in case (anyAlts, anyContext, allSameLength) of
        (False,_,_) -> return x
        (True,False,_) -> do
            W.tell ["Alternative_IDs should be contextualised with Alternative_IDs_Context"]
            return x
        (True,True,True) -> return x
        (True,True,False) -> E.throwError "Alternative_IDs_Context and Alternative_IDs \
                                          \do not have the same lengths"

checkC14ColsConsistent :: JannoRow -> RowLog JannoRow
checkC14ColsConsistent x =
    let isTypeC14        = jDateType x == Just C14
        lLabnr           = getCellLength $ jDateC14Labnr x
        lUncalBP         = getCellLength $ jDateC14UncalBP x
        lUncalBPErr      = getCellLength $ jDateC14UncalBPErr x
        anyMainColFilled = lUncalBP > 0 || lUncalBPErr > 0
        anyMainColEmpty  = lUncalBP == 0 || lUncalBPErr == 0
        allSameLength    = allEqual [lLabnr, lUncalBP, lUncalBPErr] ||
                          (lLabnr == 0 && lUncalBP == lUncalBPErr)
    in case (isTypeC14, anyMainColFilled, anyMainColEmpty, allSameLength) of
        (False, False, _, _ )   -> return x
        (False, True, _, _ )    -> E.throwError "Date_Type is not \"C14\", but either \
                                         \Date_C14_Uncal_BP or Date_C14_Uncal_BP_Err are not empty"
        (True, _, False, False) -> E.throwError "Date_C14_Labnr, Date_C14_Uncal_BP and Date_C14_Uncal_BP_Err \
                                         \do not have the same lengths"
        (True, _, False, True ) -> return x
        -- this should be an error, but we have legacy packages with this issue, so it's only a warning
        (True, _, True, _ )     -> do
            W.tell ["Date_Type is \"C14\", but either Date_C14_Uncal_BP or Date_C14_Uncal_BP_Err are empty"]
            return x

checkContamColsConsistent :: JannoRow -> RowLog JannoRow
checkContamColsConsistent x =
    let lContamination      = getCellLength $ jContamination x
        lContaminationErr   = getCellLength $ jContaminationErr x
        lContaminationMeas  = getCellLength $ jContaminationMeas x
        allSameLength       = allEqual [lContamination, lContaminationErr, lContaminationMeas]
    in case allSameLength of
        False -> E.throwError "Contamination, Contamination_Err and Contamination_Meas \
                      \do not have the same lengths"
        True  -> return x

checkRelationColsConsistent :: JannoRow -> RowLog JannoRow
checkRelationColsConsistent x =
    let lRelationTo     = getCellLength $ jRelationTo x
        lRelationDegree = getCellLength $ jRelationDegree x
        lRelationType   = getCellLength $ jRelationType x
        allSameLength   = allEqual [lRelationTo, lRelationDegree, lRelationType] ||
                          (allEqual [lRelationTo, lRelationDegree] && lRelationType == 0)
    in case allSameLength of
        False -> E.throwError "Relation_To, Relation_Degree and Relation_Type \
                      \do not have the same lengths. Relation_Type can be empty"
        True  -> return x

checkCulturalEraConsistent :: JannoRow -> RowLog JannoRow
checkCulturalEraConsistent x =
    let lCulturalEra = getCellLength $ jCulturalEra x
        lCulturalEraURL = getCellLength $ jCulturalEraURL x
    in case allEqual [lCulturalEra, lCulturalEraURL] || lCulturalEraURL == 0 of
        False -> E.throwError "Cultural_Era and Cultural_Era_URL \
                      \do not have the same lengths. Cultural_Era_URL can be empty"
        True  -> return x

checkArchaeologicalCultureConsistent :: JannoRow -> RowLog JannoRow
checkArchaeologicalCultureConsistent x =
    let lArchaeologicalCulture = getCellLength $ jArchaeologicalCulture x
        lArchaeologicalCultureURL = getCellLength $ jArchaeologicalCultureURL x
    in case allEqual [lArchaeologicalCulture, lArchaeologicalCultureURL] || lArchaeologicalCultureURL == 0 of
        False -> E.throwError "Archaeological_Culture and Archaeological_Culture_URL \
                      \do not have the same lengths. Archaeological_Culture_URL can be empty"
        True  -> return x

-- | a convenience function to construct Eigenstrat Ind entries out of jannoRows
jannoRows2EigenstratIndEntries :: JannoRows -> [EigenstratIndEntry]
jannoRows2EigenstratIndEntries (JannoRows jannoRows) = do -- list monad
    jannoRow <- jannoRows -- looping over jannoRows
    let GroupName gText = head . getListColumn . jGroupName $ jannoRow
        PoseidonID id_ = jPoseidonID jannoRow
    return $ EigenstratIndEntry id_ (sfSex (jGeneticSex jannoRow)) gText
