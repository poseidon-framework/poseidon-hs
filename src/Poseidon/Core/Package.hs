{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

module Poseidon.Core.Package (
    PoseidonYamlStruct (..),
    PoseidonPackage(..),
    PoseidonException(..),
    PackageReadOptions (..),
    LicenseSpec (..),
    findAllPoseidonYmlFiles,
    checkJannoIndConsistency,
    checkGenoFiles,
    readPoseidonYaml,
    readPoseidonPackageCollection,
    readPoseidonPackageCollectionWithSkipIndicator,
    getJointGenotypeData,
    getJointJanno,
    getJointIndividualInfo,
    getExtendedIndividualInfo,
    newMinimalPackageTemplate,
    newPackageTemplate,
    renderMismatch,
    zipWithPadding,
    writePoseidonPackage,
    defaultPackageReadOptions,
    readPoseidonPackage,
    makePseudoPackageFromGenotypeData,
    getJannoRowsFromPac,
    packagesToPackageInfos,
    getAllGroupInfo,
    validateGeno,
    validateForge,
    filterToRelevantPackages,
    getBibliographyInfo
) where

import           Poseidon.Core.BibFile          (BibEntry (..), BibTeX,
                                                 readBibTeXFile)
import           Poseidon.Core.ColumnTypesJanno (GeneticSex (..),
                                                 JannoGenotypePloidy (..),
                                                 JannoLibraryBuilt (..),
                                                 JannoPublication (..),
                                                 JannoUDG (..), PoseidonID,
                                                 unGroupName, unPoseidonID)
import           Poseidon.Core.ColumnTypesSSF   (SSFLibraryBuilt (..),
                                                 SSFUDG (..))
import           Poseidon.Core.ColumnTypesUtils (ListColumn (..),
                                                 getMaybeListColumn)
import           Poseidon.Core.Contributor      (ContributorSpec (..))
import           Poseidon.Core.EntityTypes      (EntitySpec,
                                                 HasNameAndVersion (..),
                                                 IndividualInfo (..),
                                                 IndividualInfoCollection,
                                                 PacNameAndVersion (..),
                                                 determineRelevantPackages,
                                                 isLatestInCollection,
                                                 makePacNameAndVersion,
                                                 renderNameWithVersion)
import           Poseidon.Core.GenotypeData     (GenotypeDataSpec (..),
                                                 GenotypeFileSpec (..),
                                                 joinEntries, loadGenotypeData,
                                                 loadIndividuals,
                                                 printSNPCopyProgress,
                                                 reduceGenotypeFilepaths)
import           Poseidon.Core.Janno            (JannoRow (..), JannoRows (..),
                                                 createMinimalJanno,
                                                 jannoHeaderString,
                                                 mainJannoColumns,
                                                 makeJannoHeader, readJannoFile)
import           Poseidon.Core.PoseidonVersion  (PoseidonVersion (..),
                                                 asVersion,
                                                 latestPoseidonVersion,
                                                 showPoseidonVersion,
                                                 validPoseidonVersions)
import           Poseidon.Core.SequencingSource (SeqSourceRow (..),
                                                 SeqSourceRows (..),
                                                 mainSSFColumns,
                                                 readSeqSourceFile)
import           Poseidon.Core.ServerClient     (AddColSpec (..),
                                                 BibliographyInfo (..),
                                                 ExtendedIndividualInfo (..),
                                                 GroupInfo (..),
                                                 PackageInfo (..))
import           Poseidon.Core.Utils            (LogA, PoseidonException (..),
                                                 PoseidonIO, checkFile,
                                                 checkLineEnding,
                                                 checkLineEndingIfNotZipped,
                                                 envErrorLength, envLogAction,
                                                 logDebug, logError, logInfo,
                                                 logWarning, logWithEnv,
                                                 readUtf8TextSafe,
                                                 renderPoseidonException)

import           Control.DeepSeq                (($!!))
import           Control.Exception              (catch, throwIO)
import           Control.Monad                  (filterM, forM, forM_, unless,
                                                 void, when)
import qualified Control.Monad                  as OP
import           Control.Monad.Catch            (MonadThrow, throwM, try)
import           Control.Monad.IO.Class         (MonadIO, liftIO)
import           Data.Aeson                     (FromJSON, ToJSON, object,
                                                 parseJSON, toJSON, withObject,
                                                 (.!=), (.:), (.:?), (.=))
import qualified Data.ByteString                as B
import qualified Data.ByteString.Char8          as Bchs
import           Data.Char                      (isSpace)
import           Data.Containers.ListUtils      (nubOrd)
import           Data.Csv                       (toNamedRecord)
import           Data.Either                    (lefts, rights)
import           Data.Function                  (on)
import qualified Data.HashMap.Strict            as HM
import           Data.List                      (elemIndex, group, groupBy,
                                                 intercalate, nub, sort, sortOn,
                                                 (\\))
import qualified Data.Map.Strict                as M
import           Data.Maybe                     (catMaybes, fromMaybe,
                                                 isNothing, mapMaybe)
import qualified Data.Set                       as S
import qualified Data.Text                      as T
import qualified Data.Text.Encoding             as TE
import           Data.Time                      (Day, UTCTime (..),
                                                 getCurrentTime)
import qualified Data.Vector                    as V
import           Data.Version                   (Version (..), makeVersion)
import           Data.Yaml                      (decodeEither')
import           Data.Yaml.Pretty               (defConfig, encodePretty,
                                                 setConfCompare,
                                                 setConfDropNull)
import           GHC.Generics                   (Generic)
import           Pipes                          (Pipe, Producer, cat, for,
                                                 runEffect, yield, (>->))
import           Pipes.OrderedZip               (orderCheckPipe, orderedZip,
                                                 orderedZipAll)
import qualified Pipes.Prelude                  as P
import           Pipes.Safe                     (MonadSafe, runSafeT)
import           SequenceFormats.Eigenstrat     (EigenstratIndEntry (..),
                                                 EigenstratSnpEntry (..),
                                                 GenoEntry (..), GenoLine,
                                                 Sex (..),
                                                 readEigenstratSnpFile)
import           SequenceFormats.Plink          (readBimFile)
import           System.Directory               (doesDirectoryExist,
                                                 listDirectory)
import           System.FilePath                (takeBaseName, takeDirectory,
                                                 takeExtension, takeFileName,
                                                 (</>))
import           System.IO                      (IOMode (ReadMode),
                                                 hGetContents, withFile)
import qualified Text.Layout.Table              as TLT

-- | Internal structure for YAML loading only
data PoseidonYamlStruct = PoseidonYamlStruct
    { _posYamlPoseidonVersion     :: PoseidonVersion
    , _posYamlTitle               :: String
    , _posYamlDescription         :: Maybe String
    , _posYamlContributor         :: [ContributorSpec]
    , _posYamlPackageVersion      :: Maybe Version
    , _posYamlLastModified        :: Maybe Day
    , _posYamlLicense             :: Maybe LicenseSpec
    , _posYamlGenotypeData        :: GenotypeDataSpec
    , _posYamlJannoFile           :: Maybe FilePath
    , _posYamlJannoFileChkSum     :: Maybe String
    , _posYamlSeqSourceFile       :: Maybe FilePath
    , _posYamlSeqSourceFileChkSum :: Maybe String
    , _posYamlBibFile             :: Maybe FilePath
    , _posYamlBibFileChkSum       :: Maybe String
    , _posYamlReadmeFile          :: Maybe FilePath
    , _posYamlChangelogFile       :: Maybe FilePath
    }
    deriving (Show, Eq, Generic)

data LicenseSpec = LicenseSpec
    { licenseName :: String
    , licenseURL  :: Maybe String
    , licenseFile :: Maybe FilePath
    }
    deriving (Show, Eq, Generic)

poseidonJannoFilePath :: FilePath -> PoseidonYamlStruct -> Maybe FilePath
poseidonJannoFilePath baseDir yml = (baseDir </>) <$> _posYamlJannoFile yml
poseidonSeqSourceFilePath :: FilePath -> PoseidonYamlStruct -> Maybe FilePath
poseidonSeqSourceFilePath baseDir yml = (baseDir </>) <$> _posYamlSeqSourceFile yml
poseidonBibFilePath :: FilePath -> PoseidonYamlStruct -> Maybe FilePath
poseidonBibFilePath baseDir yml = (baseDir </>) <$> _posYamlBibFile yml
poseidonReadmeFilePath :: FilePath -> PoseidonYamlStruct -> Maybe FilePath
poseidonReadmeFilePath baseDir yml = (baseDir </>) <$> _posYamlReadmeFile yml
poseidonChangelogFilePath :: FilePath -> PoseidonYamlStruct -> Maybe FilePath
poseidonChangelogFilePath baseDir yml = (baseDir </>) <$> _posYamlChangelogFile yml

instance FromJSON PoseidonYamlStruct where
    parseJSON = withObject "PoseidonYamlStruct" $ \v -> PoseidonYamlStruct
        <$> v .:   "poseidonVersion"
        <*> v .:   "title"
        <*> v .:?  "description"
        <*> v .:?  "contributor" .!= []
        <*> v .:?  "packageVersion"
        <*> v .:?  "lastModified"
        <*> v .:?  "license"
        <*> v .:   "genotypeData"
        <*> v .:?  "jannoFile"
        <*> v .:?  "jannoFileChkSum"
        <*> v .:?  "sequencingSourceFile"
        <*> v .:?  "sequencingSourceFileChkSum"
        <*> v .:?  "bibFile"
        <*> v .:?  "bibFileChkSum"
        <*> v .:?  "readmeFile"
        <*> v .:?  "changelogFile"

instance ToJSON PoseidonYamlStruct where
    toJSON x = object $ [
        "poseidonVersion" .= _posYamlPoseidonVersion x,
        "title"           .= _posYamlTitle x,
        "description"     .= _posYamlDescription x] ++
        (if not $ null (_posYamlContributor x) then ["contributor" .= _posYamlContributor x] else []) ++
        ["packageVersion"  .= _posYamlPackageVersion x,
        "lastModified"    .= _posYamlLastModified x,
        "license"         .= _posYamlLicense x,
        "genotypeData"    .= _posYamlGenotypeData x,
        "jannoFile"       .= _posYamlJannoFile x,
        "jannoFileChkSum" .= _posYamlJannoFileChkSum x,
        "sequencingSourceFile"       .= _posYamlSeqSourceFile x,
        "sequencingSourceFileChkSum" .= _posYamlSeqSourceFileChkSum x,
        "bibFile"         .= _posYamlBibFile x,
        "bibFileChkSum"   .= _posYamlBibFileChkSum x,
        "readmeFile"      .= _posYamlReadmeFile x,
        "changelogFile"   .= _posYamlChangelogFile x
        ]

instance FromJSON LicenseSpec where
    parseJSON = withObject "LicenseSpec" $ \v -> LicenseSpec
        <$> v .:  "name"
        <*> v .:? "url"
        <*> v .:? "file"

instance ToJSON LicenseSpec where
    toJSON x = object [
        "name" .= licenseName x,
        "url"  .= licenseURL x,
        "file" .= licenseFile x
        ]

instance HasNameAndVersion PoseidonYamlStruct where
    getPacName     = _posYamlTitle
    getPacVersion  = _posYamlPackageVersion

-- | A data type to represent a Poseidon Package
data PoseidonPackage = PoseidonPackage
    { posPacBaseDir             :: FilePath
    -- ^ the base directory of the YAML file
    , posPacPoseidonVersion     :: PoseidonVersion
    -- ^ the version of the package
    , posPacNameAndVersion      :: PacNameAndVersion
    -- ^ the title and version of the package
    , posPacDescription         :: Maybe String
    -- ^ the optional description string of the package
    , posPacContributor         :: [ContributorSpec]
    -- ^ the contributor(s) of the package
    , posPacLastModified        :: Maybe Day
    -- ^ the optional date of last update
    , posPacLicense             :: Maybe LicenseSpec
    , posPacGenotypeData        :: GenotypeDataSpec
    -- ^ the paths to the genotype files
    , posPacJannoFile           :: Maybe FilePath
    -- ^ the path to the janno file
    , posPacJannoInputHeader    :: V.Vector B.ByteString
    -- ^ the janno file header (in input order)
    , posPacJanno               :: JannoRows
    -- ^ the loaded janno file
    , posPacJannoFileChkSum     :: Maybe String
    -- ^ the optional jannofile checksum
    , posPacSeqSourceFile       :: Maybe FilePath
    -- ^ the path to the seqSource file
    , posPacSeqSource           :: SeqSourceRows
    -- ^ the loaded seqSource file
    , posPacSeqSourceFileChkSum :: Maybe String
    -- ^ the optional seqSource file checksum
    , posPacBibFile             :: Maybe FilePath
    -- ^ the path to the BibTeX file
    , posPacBib                 :: BibTeX
    -- ^ the loaded bibliography file
    , posPacBibFileChkSum       :: Maybe String
    -- ^ the optional bibfile chksum
    , posPacReadmeFile          :: Maybe FilePath
    -- ^ the path to the README file
    , posPacChangelogFile       :: Maybe FilePath
    -- ^ the path to the CHANGELOG file
    }
    deriving (Show, Eq, Generic)

instance Ord PoseidonPackage where
    compare pacA pacB = compare (getPacName pacA, getPacVersion pacA) (getPacName pacB, getPacVersion pacB)

instance HasNameAndVersion PoseidonPackage where
    getPacName = getPacName . posPacNameAndVersion
    getPacVersion = getPacVersion . posPacNameAndVersion

data PackageReadOptions = PackageReadOptions
    { _readOptIgnoreChecksums     :: Bool
    -- ^ whether to ignore all checksums
    , _readOptIgnoreGeno          :: Bool
    -- ^ whether to ignore missing genotype files, useful for developer use cases
    , _readOptGenoCheck           :: Bool
    -- ^ whether to check the SNPs of the genotypes
    , _readOptFullGeno            :: Bool
    -- ^ whether to check all SNPs or only the first 100
    , _readOptStrandChecks        :: Bool
    -- ^ whether to perform strand checks
    , _readOptSkipIncongruentSnps :: Bool
    -- ^ whether to skip incongruent SNPs
    , _readOptIgnorePosVersion    :: Bool
    -- ^ whether to ignore the Poseidon version of an input package.
    , _readOptOnlyLatest          :: Bool
    -- ^ whether to keep multiple versions of the same package (True) or just the latest one (False)
    , _readOptMandatoryJannoCols  :: [Bchs.ByteString]
    -- ^ .janno columns that should be treated as mandatory
    , _readOptMandatorySSFCols    :: [Bchs.ByteString]
    -- ^ .ssf columns that should be treated as mandatory
    }

-- Even though PlinkPopNameAsFamily is a sensible default, I would like to force the API to demand this explicitly
-- from the client caller, since we typically get this as an option from the CLI, and it would be wrong not to explicitly
-- pass it on to the package read system.
defaultPackageReadOptions :: PackageReadOptions
defaultPackageReadOptions = PackageReadOptions {
      _readOptIgnoreChecksums      = False
    , _readOptIgnoreGeno           = False
    , _readOptGenoCheck            = True
    , _readOptFullGeno             = False
    , _readOptStrandChecks         = False
    , _readOptSkipIncongruentSnps         = False
    , _readOptIgnorePosVersion     = False
    , _readOptOnlyLatest           = False
    , _readOptMandatoryJannoCols   = []
    , _readOptMandatorySSFCols     = []
    }

readPoseidonPackageCollection :: PackageReadOptions
                              -> [FilePath] -- ^ A list of base directories where to search in
                              -> PoseidonIO [PoseidonPackage] -- ^ A list of returned poseidon packages
readPoseidonPackageCollection opts baseDirs = fst <$> readPoseidonPackageCollectionWithSkipIndicator opts baseDirs

-- | a utility function to load all poseidon packages found recursively in multiple base directories.
-- This also takes care of smart filtering and duplication checks. Exceptions lead to skipping packages and outputting
-- warnings. A flag is returned for whether packages were skipped (needed for validate)
readPoseidonPackageCollectionWithSkipIndicator :: PackageReadOptions
                              -> [FilePath] -- ^ A list of base directories where to search in
                              -> PoseidonIO ([PoseidonPackage], Bool) -- ^ A list of returned poseidon packages and a flag for whether packages were skipped
readPoseidonPackageCollectionWithSkipIndicator opts baseDirs = do
    logInfo "Checking base directories... "
    goodDirs <- catMaybes <$> mapM checkIfBaseDirExists baseDirs
    logInfo "Searching POSEIDON.yml files... "
    posFilesAllVersions <- liftIO $ concat <$> mapM findAllPoseidonYmlFiles goodDirs
    logInfo $ show (length posFilesAllVersions) ++ " found"
    posFiles <- if _readOptIgnorePosVersion opts
                then return posFilesAllVersions
                else do
                    logInfo "Checking Poseidon versions... "
                    filterByPoseidonVersion posFilesAllVersions
    logInfo "Initializing packages... "
    eitherPackages <- mapM tryDecodePoseidonPackage $ zip [1..] posFiles
    -- notifying the users of package problems
    skipIndicator <- if null . lefts $ eitherPackages then return False else do
        logWarning "Some packages were skipped due to issues:"
        forM_ (zip posFiles eitherPackages) $ \(posF, epac) -> do
            case epac of
                Left e -> do
                    logWarning $ "In the package described in " ++ posF ++ ":"
                    logWarning $ renderPoseidonException e
                _ -> return ()
        return True
    let loadedPackages = rights eitherPackages
    -- filter the package list to only latest packages, if this is requested
    filteredPackageList <-
            if _readOptOnlyLatest opts
            then filterM (isLatestInCollection loadedPackages) loadedPackages
            else pure $ loadedPackages
    -- check if any packages appear more than once
    let duplicateGroups =   filter ((>1) . length)
                          . groupBy (\a b -> makePacNameAndVersion a == makePacNameAndVersion b)
                          . sortOn makePacNameAndVersion $ filteredPackageList
    unless (null duplicateGroups) $ do
        logError "There are duplicated packages in this package collection:"
        forM_ duplicateGroups $ \xs -> do
            logError $ "Duplicate package " ++ show (posPacNameAndVersion $ head xs) ++ " found at"
            forM_ xs $ \x -> do
                logError $ "  " ++ posPacBaseDir x
            throwM . PoseidonCollectionException $ "Detected duplicate packages."
    -- report number of valid packages
    let finalPackageList = sort filteredPackageList
    logInfo $ "Packages loaded: " ++ (show . length $ finalPackageList)
    -- warn about adjustments to old package versions
    OP.when (any (\x -> asVersion (posPacPoseidonVersion x) < makeVersion [3,0,0]) finalPackageList) $ do
        logWarning "For packages below Poseidon v3.0.0 (poseidonVersion) values in the .janno \
                   \columns Endogenous and Damage were rescaled from percent (0-100) to \
                   \fractions (0-1)."
    -- return package list
    return (finalPackageList, skipIndicator)
  where
    checkIfBaseDirExists :: FilePath -> PoseidonIO (Maybe FilePath)
    checkIfBaseDirExists p = do
        exists <- liftIO $ doesDirectoryExist p
        if exists
        then return (Just p)
        else do
            logWarning $ "Base directory (-d) " ++ show p ++ " does not exist"
            return Nothing
    filterByPoseidonVersion :: [FilePath] -> PoseidonIO [FilePath]
    filterByPoseidonVersion posFiles = do
        eitherPaths <- liftIO $ mapM isInVersionRange posFiles
        mapM_ (logWarning . renderPoseidonException) $ lefts eitherPaths
        return $ rights eitherPaths
        where
            isInVersionRange :: FilePath -> IO (Either PoseidonException FilePath)
            isInVersionRange posFile = do
                content <- readFile' posFile
                let posLines = lines content
                -- This implementation only works with a true YAML file.
                -- But technically also JSON is YAML. If somebody prepares
                -- a POSEIDON.yml file in JSON format, a wrong version
                -- can not be caught.
                case elemIndex "poseidonVersion:" (map (take 16) posLines) of
                    Nothing -> return $ Left $ PoseidonPackageMissingVersionException posFile
                    Just n -> do
                        let versionLine = posLines !! n
                            versionString = filter (not . isSpace) $ drop 16 versionLine
                        if versionString `elem` map showPoseidonVersion validPoseidonVersions
                        then return $ Right posFile
                        else return $ Left $ PoseidonPackageVersionException posFile versionString
            readFile' :: FilePath -> IO String
            readFile' filename = withFile filename ReadMode $ \handle -> do
                theContent <- hGetContents handle
                mapM return theContent
    tryDecodePoseidonPackage :: (Integer, FilePath) -> PoseidonIO (Either PoseidonException PoseidonPackage)
    tryDecodePoseidonPackage (numberPackage, path) = do
        logDebug $ "Package " ++ show numberPackage ++ ": " ++ path
        try . readPoseidonPackage opts $ path

readPoseidonYaml :: FilePath -> IO PoseidonYamlStruct
readPoseidonYaml path = do
    bs <- liftIO $ B.readFile path
    case decodeEither' bs of
        Left err -> throwM $ PoseidonYamlParseException path err
        Right x  -> return x

-- | A function to read in a poseidon package from a YAML file. Note that this function calls the addFullPaths function to
-- make paths absolute.
readPoseidonPackage :: PackageReadOptions
                    -> FilePath -- ^ the file path to the yaml file
                    -> PoseidonIO PoseidonPackage -- ^ the returning package returned in the IO monad.
readPoseidonPackage opts ymlPath = do
    let baseDir = takeDirectory ymlPath

    -- read yml files
    yml@(PoseidonYamlStruct ver tit des con pacVer mod_ lic geno jannoF jannoC seqSourceF seqSourceC bibF bibC readF changeF) <-
        liftIO $ readPoseidonYaml ymlPath
    checkYML yml

    -- file existence and checksum test
    checkFiles baseDir (_readOptIgnoreChecksums opts) (_readOptIgnoreGeno opts) yml

    -- read janno (or fill with empty dummy object)
    indEntries <- loadIndividuals baseDir geno
    let isVCF = case genotypeFileSpec geno of
            GenotypeVCF _ _ -> True
            _               -> False

    (loadedJannoHeader, janno) <- case poseidonJannoFilePath baseDir yml of
        Nothing -> do
            -- create minimal, but fail if more cols are mandatory
            let extraMandatoryColumns = filter (`notElem` mainJannoColumns) $ _readOptMandatoryJannoCols opts
            if null extraMandatoryColumns
            then do
                let minimalJanno = createMinimalJanno indEntries
                    minimalJannoHeader = makeJannoHeader minimalJanno
                return (minimalJannoHeader, minimalJanno)
            else throwM $ PoseidonPackageException $
                "Missing mandatory .janno columns: " ++ intercalate ", " (map Bchs.unpack extraMandatoryColumns)
        Just p -> do
            (loadedHeader, loadedJanno) <- readJannoFile ver (_readOptMandatoryJannoCols opts) p
            liftIO $ checkJannoIndConsistency tit loadedJanno indEntries isVCF
            return (V.fromList loadedHeader, loadedJanno)

    -- read seqSource
    seqSource <- case poseidonSeqSourceFilePath baseDir yml of
        Nothing -> do
            -- create minimal, but fail if more cols are mandatory
            let extraMandatoryColumns = filter (`notElem` mainSSFColumns) $ _readOptMandatorySSFCols opts
            if null extraMandatoryColumns
            then return mempty
            else throwM $ PoseidonPackageException $
                "Missing mandatory .ssf columns: " ++ intercalate ", " (map Bchs.unpack extraMandatoryColumns)
        Just p  -> readSeqSourceFile ver (_readOptMandatorySSFCols opts) p
    checkSeqSourceJannoConsistency tit seqSource janno

    -- read bib (or fill with empty list)
    bib <- case poseidonBibFilePath baseDir yml of
        Nothing -> return ([] :: BibTeX)
        Just p  -> readBibTeXFile p
    liftIO $ checkJannoBibConsistency tit janno bib

    when (_readOptFullGeno opts) $ do
        logInfo $ "Trying to parse genotype data for package: " ++ tit

    -- test reading of README and CHANGELOG to find encoding issues
    _ <- case poseidonReadmeFilePath baseDir yml of
            Nothing -> return Nothing
            Just fn -> readUtf8TextSafe fn
    _ <- case poseidonChangelogFilePath baseDir yml of
            Nothing -> return Nothing
            Just fn -> readUtf8TextSafe fn

    -- create PoseidonPackage
    let pac = PoseidonPackage baseDir ver (PacNameAndVersion tit pacVer) des con mod_ lic geno jannoF loadedJannoHeader janno jannoC seqSourceF seqSource seqSourceC bibF bib bibC readF changeF

    -- validate genotype data
    when (not (_readOptIgnoreGeno opts) && _readOptGenoCheck opts) $
        validateGeno pac (_readOptFullGeno opts)

    -- return complete, valid package
    return pac

checkYML :: PoseidonYamlStruct -> PoseidonIO ()
checkYML yml = do
    let contributors = _posYamlContributor yml
    when (null contributors) $ do
        logWarning $ "Contributor missing in POSEIDON.yml file of package " ++ renderNameWithVersion yml

validateGeno :: PoseidonPackage -> Bool -> PoseidonIO ()
validateGeno pac checkFullGeno = do
    logA <- envLogAction
    errLength <- envErrorLength
    let jannoRows = getJannoRowsFromPac pac
    let maybeCheckPloidyPipe =
            if posPacPoseidonVersion pac >= PoseidonVersion (makeVersion [3, 0, 0]) then
                let ploidyList = map jGenotypePloidy jannoRows
                    indivNames = map (Bchs.unpack . unPoseidonID . jPoseidonID) jannoRows
                in  checkPloidy logA ploidyList indivNames
            else
                cat
    liftIO $ catch (
        runSafeT $ do
            eigenstratProd <- loadGenotypeData (posPacBaseDir pac) (posPacGenotypeData pac)
            -- check all or only the first 100 SNPs
            if checkFullGeno
            then do
                currentTime <- liftIO getCurrentTime
                runEffect $ eigenstratProd >-> printSNPCopyProgress logA currentTime >-> maybeCheckPloidyPipe >-> P.drain
                -- runEffect $ eigenstratProd >-> printSNPCopyProgress logA currentTime >-> P.drain
            else
                runEffect $ eigenstratProd >-> P.take 100 >-> maybeCheckPloidyPipe >-> P.drain
                -- runEffect $ eigenstratProd >-> P.take 100 >-> P.drain
        ) (throwIO . PoseidonGenotypeExceptionForward errLength)
  where
    checkPloidy logA ploidyList indivNames = for cat $ \(_, genoLine) -> do
        let illegals =
                map (\(_, ind, _) -> renderNameWithVersion pac ++ ": " ++ ind) .
                filter (\(ploidy, _, geno) -> ploidy == Just Haploid && geno == Het) .
                zip3 ploidyList indivNames . V.toList $ genoLine
        unless (null illegals) $ do
            logWithEnv logA . logDebug $ "The following samples have heterozygote genotypes despite being annotated as \"haploid\" in the Janno file:"
            mapM_ (logWithEnv logA . logDebug) illegals
            liftIO . throwIO $ PoseidonGenotypeException "Illegal heterozygote genotypes for individuals marked as 'haploid' in the Janno file. Choose --logMode VerboseLog to output more"

validateForge :: [PoseidonPackage] -> Bool -> PoseidonIO ()
validateForge pacs strandcheck = do
    logA <- envLogAction
    errLength <- envErrorLength
    liftIO $ catch (
        runSafeT $ do
            currentTime <- liftIO getCurrentTime
            eigenstratProd <- getJointGenotypeData logA False strandcheck False pacs Nothing
            runEffect $ eigenstratProd >-> printSNPCopyProgress logA currentTime >-> P.drain
        ) (throwIO . PoseidonGenotypeExceptionForward errLength)

-- throws exception if any file is missing or checksum is incorrect
checkFiles :: FilePath -> Bool -> Bool -> PoseidonYamlStruct -> PoseidonIO ()
checkFiles baseDir ignoreChecksums ignoreGenotypeFilesMissing yml = do
    -- Check README File
    case poseidonReadmeFilePath baseDir yml of
        Nothing -> return ()
        Just fn -> checkFile fn Nothing
    -- Check CHANGELOG File
    case poseidonChangelogFilePath baseDir yml of
        Nothing -> return ()
        Just fn -> checkFile fn Nothing
    -- Check Bib File
    case poseidonBibFilePath baseDir yml of
        Nothing -> return ()
        Just fn -> if ignoreChecksums
                   then checkFile fn Nothing
                   else do
                       checkLineEnding fn
                       checkFile fn $ _posYamlBibFileChkSum yml
    -- Check Janno File
    case poseidonJannoFilePath baseDir yml of
        Nothing -> return ()
        Just fn -> if ignoreChecksums
                   then checkFile fn Nothing
                   else do
                       checkLineEnding fn
                       checkFile fn $ _posYamlJannoFileChkSum yml
    -- Check SeqSource File
    case poseidonSeqSourceFilePath baseDir yml of
        Nothing -> return ()
        Just fn -> if ignoreChecksums
                   then checkFile fn Nothing
                   else do
                       checkLineEnding fn
                       checkFile fn $ _posYamlSeqSourceFileChkSum yml
    -- Check Genotype files
    unless ignoreGenotypeFilesMissing $ do
        checkGenoFiles ignoreChecksums baseDir (genotypeFileSpec (_posYamlGenotypeData yml))

checkGenoFiles :: Bool -> FilePath -> GenotypeFileSpec -> PoseidonIO ()
checkGenoFiles True d (GenotypeEigenstrat genoF _ snpF _ indF _) = do
    checkFile (d </> genoF) Nothing
    checkFile (d </> snpF)  Nothing
    checkFile (d </> indF)  Nothing
checkGenoFiles False d (GenotypeEigenstrat genoF genoFc snpF snpFc indF indFc) = do
    checkLineEndingIfNotZipped (d </> genoF)
    checkFile (d </> genoF) genoFc
    checkLineEndingIfNotZipped (d </> snpF)
    checkFile (d </> snpF)  snpFc
    checkLineEndingIfNotZipped (d </> indF)
    checkFile (d </> indF)  indFc
checkGenoFiles True d (GenotypePlink genoF _ snpF _ indF _) = do
    checkFile (d </> genoF) Nothing
    checkFile (d </> snpF)  Nothing
    checkFile (d </> indF)  Nothing
checkGenoFiles False d (GenotypePlink genoF genoFc snpF snpFc indF indFc) = do
    checkFile (d </> genoF) genoFc
    checkLineEndingIfNotZipped (d </> snpF)
    checkFile (d </> snpF)  snpFc
    checkLineEndingIfNotZipped (d </> indF)
    checkFile (d </> indF)  indFc
checkGenoFiles True d (GenotypeVCF genoF _) = do
    checkFile (d </> genoF) Nothing
checkGenoFiles False d (GenotypeVCF genoF genoFc) = do
    checkLineEndingIfNotZipped (d </> genoF)
    checkFile (d </> genoF) genoFc

-- the last flag is important for reading VCFs, which can lack group and sex information.
checkJannoIndConsistency :: String -> JannoRows -> [EigenstratIndEntry] -> Bool -> IO ()
checkJannoIndConsistency pacName (JannoRows rows) indEntries isVCF = do
    let genoIDs         = [ x | EigenstratIndEntry  x _ _ <- indEntries]
        genoSexs        = [ x | EigenstratIndEntry  _ x _ <- indEntries]
        genoGroups      = [ x | EigenstratIndEntry  _ _ x <- indEntries]
    let jannoIDs        = map (unPoseidonID . jPoseidonID) rows
        jannoSexs       = map (sfSex . jGeneticSex) rows
        jannoGroups     = map (unGroupName . head . getListColumn . jGroupName) rows
    let idMis           = genoIDs /= jannoIDs
        sexMis          = genoSexs /= jannoSexs
        groupMis        = genoGroups /= jannoGroups
    let sexAllUnknown = all (==Unknown) genoSexs
        groupsAllUnknown = all (=="unknown") genoGroups
    when idMis $ throwM $ PoseidonCrossFileConsistencyException pacName $
        "Individual ID mismatch between genotype data (left) and .janno files (right): " ++
        renderMismatch (map show genoIDs) (map show jannoIDs)
    when (sexMis && not (isVCF && sexAllUnknown)) $ throwM $ PoseidonCrossFileConsistencyException pacName $
        "Individual Sex mismatch between genotype data (left) and .janno files (right): " ++
        renderMismatch (map show genoSexs) (map show jannoSexs)
    when (groupMis && not (isVCF && groupsAllUnknown)) $ throwM $ PoseidonCrossFileConsistencyException pacName $
        "Individual GroupID mismatch between genotype data (left) and .janno files (right). Note \
        \that this could be due to a wrong Plink file population-name encoding \
        \(see the --inPlinkPopName option). " ++
        renderMismatch (map show genoGroups) (map show jannoGroups)

renderMismatch :: [String] -> [String] -> String
renderMismatch a b =
    let misMatchList = map (\ (x, y) -> "(" ++ x ++ " = " ++ y ++ ")")
                       (filter (uncurry (/=)) $ zipWithPadding "?" "?" a b)
    in if length misMatchList > 5
       then intercalate ", " (take 5 misMatchList) ++ ", ..."
       else intercalate ", " misMatchList

zipWithPadding :: a -> b -> [a] -> [b] -> [(a,b)]
zipWithPadding a b (x:xs) (y:ys) = (x,y) : zipWithPadding a b xs ys
zipWithPadding a _ []     ys     = zip (repeat a) ys
zipWithPadding _ b xs     []     = zip xs (repeat b)

checkSeqSourceJannoConsistency :: String -> SeqSourceRows -> JannoRows -> PoseidonIO ()
checkSeqSourceJannoConsistency pacName (SeqSourceRows sRows) (JannoRows jRows) = do
    checkPoseidonIDOverlap
    checkUDGandLibraryBuiltOverlap
    where
        js = [(jPoseidonID r, jUDG r, jLibraryBuilt r) | r <- jRows]
        ss = [(getMaybeListColumn $ sPoseidonID r, sUDG r, sLibraryBuilt r) | r <- sRows]
        checkPoseidonIDOverlap :: PoseidonIO ()
        checkPoseidonIDOverlap = do
            let flatSeqSourceIDs = nubOrd $ concat $ [a | (a,_,_) <- ss]
                jannoIDs = S.fromList [a | (a,_,_) <- js]
                misMatch = filter (`S.notMember` jannoIDs) flatSeqSourceIDs
            unless (null misMatch) $ do
                logWarning $ "The .ssf file in the package " ++ pacName ++
                    " features Poseidon_IDs that are not in the package: " ++ (intercalate ", " . map show $ misMatch)
        checkUDGandLibraryBuiltOverlap :: PoseidonIO ()
        checkUDGandLibraryBuiltOverlap = do
            mapM_ checkOneIndividual js
            where
                -- all .ssf rows for each Poseidon_ID, in .ssf order, to avoid
                -- scanning the whole .ssf file for every .janno row
                ssByID :: M.Map PoseidonID [(Maybe SSFUDG, Maybe SSFLibraryBuilt)]
                ssByID = M.fromListWith (flip (++))
                    [(i, [(b, c)]) | (a,b,c) <- ss, i <- nubOrd a]
                checkOneIndividual :: (PoseidonID, Maybe JannoUDG, Maybe JannoLibraryBuilt) -> PoseidonIO ()
                checkOneIndividual (jannoPoseidonID, jannoUDG, jannoLibraryBuilt) = do
                    let relevantSeqSourceRows = M.findWithDefault [] jannoPoseidonID ssByID
                        allSeqSourceUDGs = catMaybes $ [b | (b,_) <- relevantSeqSourceRows]
                        allSeqSourceLibraryBuilts = catMaybes $ [c | (_,c) <- relevantSeqSourceRows]
                    case jannoUDG of
                        Nothing -> return ()
                        Just j -> unless (all (compareU j) allSeqSourceUDGs) $
                            throwM $ PoseidonCrossFileConsistencyException pacName $
                            "The information on UDG treatment in .janno and .ssf do not match" ++
                            " for the individual: " ++ show jannoPoseidonID ++ " (" ++ show j ++ " <> " ++ show allSeqSourceUDGs ++ ")"
                    case jannoLibraryBuilt of
                        Nothing -> return ()
                        Just j -> unless (all (compareL j) allSeqSourceLibraryBuilts) $
                            throwM $ PoseidonCrossFileConsistencyException pacName $
                            "The information on library strandedness in .janno and .ssf do not match" ++
                            " for the individual: " ++ show jannoPoseidonID ++ " (" ++ show j ++ " <> " ++ show allSeqSourceLibraryBuilts ++ ")"
                compareU :: JannoUDG -> SSFUDG -> Bool
                compareU Mixed _        = True
                compareU Minus SSFMinus = True
                compareU Half  SSFHalf  = True
                compareU Plus  SSFPlus  = True
                compareU _     _        = False
                compareL :: JannoLibraryBuilt -> SSFLibraryBuilt -> Bool
                compareL MixedSSDS _     = True
                compareL DS        SSFDS = True
                compareL SS        SSFSS = True
                compareL _         _     = False

checkJannoBibConsistency :: String -> JannoRows -> BibTeX -> IO ()
checkJannoBibConsistency pacName (JannoRows rows) bibtex = do
    -- Cross-file consistency
    let literatureInJanno = map show $ nubOrd . concatMap getListColumn . mapMaybe jPublication $ rows
        literatureInBib = S.fromList $ map bibEntryId bibtex
        literatureNotInBibButInJanno = filter (`S.notMember` literatureInBib) literatureInJanno
    unless (null literatureNotInBibButInJanno) $ throwM $ PoseidonCrossFileConsistencyException pacName $
        "The following papers lack BibTeX entries: " ++
        intercalate ", " literatureNotInBibButInJanno

findAllPoseidonYmlFiles :: FilePath -> IO [FilePath]
findAllPoseidonYmlFiles baseDir = do
    entries <- listDirectory baseDir
    let posFiles = map (baseDir </>) $ filter (=="POSEIDON.yml") entries
    subDirs <- filterM doesDirectoryExist . map (baseDir </>) $ filter (not . isHidden) entries
    morePosFiles <- fmap concat . mapM findAllPoseidonYmlFiles $ subDirs
    return $ posFiles ++ morePosFiles

isHidden :: FilePath -> Bool
isHidden p = case takeFileName p of
    '.':_ -> True
    _     -> False

-- | A function to read genotype data jointly from multiple packages
getJointGenotypeData :: MonadSafe m =>
                        LogA -- ^ how messages should be logged
                     -> Bool -- ^ whether to generate an intersection instead of union of input sites
                     -> Bool -- ^ whether to check strand consistency
                     -> Bool -- ^ whether to skip incongruent SNPs
                     -> [PoseidonPackage] -- ^ A list of poseidon packages.
                     -> Maybe FilePath -- ^ a genotype file to select SNPs from
                     -> m (Producer (EigenstratSnpEntry, GenoLine) m ())
                     -- ^ a pair of the EigenstratIndEntries and a Producer over the Snp position values and the genotype line, joined across all packages.
getJointGenotypeData logA intersect strandcheck skipIncongruentSnps pacs maybeSnpFile = do
    genotypeProducers <- sequence [loadGenotypeData (posPacBaseDir pac) (posPacGenotypeData pac) | pac <- pacs]
    let nrInds          = map (length . getJannoRows . posPacJanno) pacs
        pacNames        = map getPacName pacs
        prod            = orderedZipAll compFunc genotypeProducers >->
                                P.filter filterUnionOrIntersection >-> joinEntryPipe logA nrInds strandcheck skipIncongruentSnps pacNames
    jointProducer <- case maybeSnpFile of
        Nothing -> do
            return prod
        Just fn -> do
            let snpProd = loadBimOrSnpFile fn >-> orderCheckPipe compFunc3
            return $ (orderedZip compFunc2 snpProd prod >> return [()]) >-> selectSnps (sum nrInds)
    return (void jointProducer) -- the void here just replaces a list of return values [(), (), ()] from the orderedZip to a single ()
  where
    compFunc :: (EigenstratSnpEntry, GenoLine) -> (EigenstratSnpEntry, GenoLine) -> Ordering
    compFunc (EigenstratSnpEntry c1 p1 _ _ _ _, _) (EigenstratSnpEntry c2 p2 _ _ _ _, _) = compare (c1, p1) (c2, p2)
    compFunc2 :: EigenstratSnpEntry -> (EigenstratSnpEntry, GenoLine) -> Ordering
    compFunc2 (EigenstratSnpEntry c1 p1 _ _ _ _) (EigenstratSnpEntry c2 p2 _ _ _ _, _) = compare (c1, p1) (c2, p2)
    compFunc3 :: EigenstratSnpEntry -> EigenstratSnpEntry -> Ordering
    compFunc3 (EigenstratSnpEntry c1 p1 _ _ _ _) (EigenstratSnpEntry c2 p2 _ _ _ _) = compare (c1, p1) (c2, p2)
    filterUnionOrIntersection :: [Maybe (EigenstratSnpEntry, GenoLine)] -> Bool
    filterUnionOrIntersection maybeTuples = not intersect || not (any isNothing maybeTuples)
    selectSnps :: (Monad m) => Int -> Pipe (Maybe EigenstratSnpEntry, Maybe (EigenstratSnpEntry, GenoLine)) (EigenstratSnpEntry, GenoLine) m r
    selectSnps n = for cat $ \case
        (Just _, Just (es, gl)) -> yield (es, gl)
        (Just snp, Nothing) -> unless intersect $ yield (snp, V.replicate n Missing)
        _ ->  return ()

getJointJanno :: [PoseidonPackage] -> JannoRows
getJointJanno pacs = mconcat $ map posPacJanno pacs

getJannoRowsFromPac :: PoseidonPackage -> [JannoRow]
getJannoRowsFromPac pac = let (JannoRows rows) = posPacJanno pac in rows

-- | A pipe to merge the genotype entries from multiple packages.
-- Uses the `joinEntries` function and catches exceptions to skip the respective SNPs.
joinEntryPipe :: (MonadIO m) => LogA -> [Int] -> Bool -> Bool -> [String] -> Pipe [Maybe (EigenstratSnpEntry, GenoLine)] (EigenstratSnpEntry, GenoLine) m r
joinEntryPipe logA nrInds strandCheck skipIncongruentSnps pacNames = for cat $ \maybeEntries -> do
    case joinEntries nrInds pacNames strandCheck maybeEntries of
        Left err ->
            if skipIncongruentSnps then do
                logWithEnv logA . logDebug $ err
                logWithEnv logA . logDebug $ "Skipping this SNP"
                return ()
            else do
                let tableH = ["Package", "SNP ID", "Chrom", "Pos", "GenPos", "Ref", "Alt"]
                    tableB = zipWith makeSnpTableRow pacNames maybeEntries
                    colSpecs = replicate (length tableH) (TLT.column (TLT.expandUntil 60) TLT.def TLT.def TLT.def)
                    refAltTable = TLT.tableString colSpecs TLT.asciiRoundS (TLT.titlesH tableH) [TLT.rowsG tableB]
                liftIO . throwIO . PoseidonGenotypeException $
                   "\n" ++
                   refAltTable ++
                   "\n" ++
                   "Incongruent SNP entries: " ++ err ++ " " ++
                   (if strandCheck then "" else "Could this be due to strand-flips? If so, consider using --strandCheck. ") ++
                   "In forge you can skip all offending SNPs with --skipIncongruentSNPs."
        Right Nothing -> return ()
        Right (Just (eigenstratSnpEntry, genoLine)) -> yield (eigenstratSnpEntry, genoLine)

makeSnpTableRow :: String -> Maybe (EigenstratSnpEntry, GenoLine) -> [String]
makeSnpTableRow p Nothing = [p, "", "", "", "", "", ""]
makeSnpTableRow p (Just (x, _)) = [
     p
   , Bchs.unpack $ snpId x
   , show $ snpChrom x
   , show $ snpPos x
   , show $ snpGeneticPos x
   , [snpRef x], [snpAlt x]
   ]

loadBimOrSnpFile :: (MonadSafe m) => FilePath -> Producer EigenstratSnpEntry m ()
loadBimOrSnpFile fn
    | takeExtension fn `elem` [".snp", ".snp.gz"] = readEigenstratSnpFile fn
    | takeExtension fn `elem` [".bim", ".bim.gz"] = readBimFile fn
    | otherwise                  = throwM (PoseidonGenotypeException "option snpFile requires file endings to be *.snp or *.bim or *.snp.gz or *.bim.gz")

-- | A function to create a minimal POSEIDON package
newMinimalPackageTemplate :: (MonadThrow m) => FilePath -> String -> GenotypeDataSpec -> m PoseidonPackage
newMinimalPackageTemplate baseDir name gd = do
    reducedGD <- snd <$> reduceGenotypeFilepaths gd
    return $ PoseidonPackage {
        posPacBaseDir = baseDir
    ,   posPacPoseidonVersion = latestPoseidonVersion
    ,   posPacNameAndVersion = PacNameAndVersion name Nothing
    ,   posPacDescription = Nothing
    ,   posPacContributor = []
    ,   posPacLastModified = Nothing
    ,   posPacLicense = Nothing
    ,   posPacGenotypeData = reducedGD
    ,   posPacJannoFile = Nothing
    ,   posPacJannoInputHeader = mempty
    ,   posPacJanno = mempty
    ,   posPacJannoFileChkSum = Nothing
    ,   posPacSeqSourceFile = Nothing
    ,   posPacSeqSource = mempty
    ,   posPacSeqSourceFileChkSum = Nothing
    ,   posPacBibFile = Nothing
    ,   posPacBib = [] :: BibTeX
    ,   posPacBibFileChkSum = Nothing
    ,   posPacReadmeFile = Nothing
    ,   posPacChangelogFile = Nothing
    }

makePseudoPackageFromGenotypeData :: GenotypeDataSpec -> PoseidonIO PoseidonPackage
makePseudoPackageFromGenotypeData gd = do
    (baseDir, reducedGenotypeDataSpec) <- reduceGenotypeFilepaths gd
    let pacName = case genotypeFileSpec reducedGenotypeDataSpec of
            GenotypeEigenstrat fn _ _ _ _ _ -> takeBaseNameSmart fn
            GenotypePlink      fn _ _ _ _ _ -> takeBaseNameSmart fn
            GenotypeVCF        fn _         -> takeBaseNameSmart fn
    inds <- loadIndividuals baseDir reducedGenotypeDataSpec
    newPackageTemplate baseDir pacName reducedGenotypeDataSpec (Just (Left inds)) mempty []
  where
    takeBaseNameSmart fn =
        if takeExtension fn == ".gz" then takeBaseName (take (length fn - 3) fn) else takeBaseName fn

-- | A function to create a more complete POSEIDON package
-- This will take only the filenames of the provided files, so it assumes that the files will be copied into
-- the directory into which the YAML file will be written
newPackageTemplate ::
       FilePath
    -> String
    -> GenotypeDataSpec
    -> Maybe (Either [EigenstratIndEntry] JannoRows)
    -> SeqSourceRows
    -> BibTeX
    -> PoseidonIO PoseidonPackage
newPackageTemplate baseDir name genoData indsOrJanno seqSource bib = do
    (UTCTime today _) <- liftIO getCurrentTime
    minimalTemplate <- newMinimalPackageTemplate baseDir name genoData
    let fluffedUpTemplate = minimalTemplate {
            posPacDescription = Just "Empty package template. Please add a description"
        ,   posPacContributor = []
        ,   posPacNameAndVersion = PacNameAndVersion name (Just $ makeVersion [0, 1, 0])
        ,   posPacLastModified = Just today
        }
        jannoFilledTemplate     = completeJannoSpec name indsOrJanno fluffedUpTemplate
        seqSourceFilledTemplate = completeSeqSourceSpec name seqSource jannoFilledTemplate
        bibFilledTemplate       = completeBibSpec name bib seqSourceFilledTemplate
    return bibFilledTemplate
    where
        completeJannoSpec _ Nothing inTemplate = inTemplate
        completeJannoSpec name_ (Just (Left a)) inTemplate =
            inTemplate {
                posPacJannoFile = Just $ name_ ++ ".janno",
                posPacJanno = createMinimalJanno a
            }
        completeJannoSpec name_ (Just (Right b)) inTemplate =
            inTemplate {
                posPacJannoFile = Just $ name_ ++ ".janno",
                posPacJanno = b
            }
        completeSeqSourceSpec _ (SeqSourceRows []) inTemplate = inTemplate
        completeSeqSourceSpec name_ xs inTemplate =
            inTemplate {
                posPacSeqSourceFile = Just $ name_ ++ ".ssf",
                posPacSeqSource = xs
            }
        completeBibSpec _ [] inTemplate = inTemplate
        completeBibSpec name_ xs inTemplate =
            inTemplate {
                posPacBibFile = Just $ name_ ++ ".bib",
                posPacBib = xs
            }

writePoseidonPackage :: PoseidonPackage -> IO ()
writePoseidonPackage (
    PoseidonPackage
    baseDir ver nameAndVer des con mod_ lic geno
    jannoF _ _ jannoC
    seqSourceF _ seqSourceC bibF _ bibFC readF changeF
    ) = do
    let yamlPac = PoseidonYamlStruct ver (getPacName nameAndVer) des con (getPacVersion nameAndVer) mod_ lic geno jannoF jannoC seqSourceF seqSourceC bibF bibFC readF changeF
        outF = baseDir </> "POSEIDON.yml"
    B.writeFile outF $!! encodePretty opts yamlPac
    where
        opts = setConfDropNull True $ setConfCompare (compare `on` fieldIndex) defConfig
        fieldIndex s = fromMaybe (length fields) $ s `elemIndex` fields
        fields = [
          "poseidonVersion",
          "title",
          "description",
          "contributor",
          "name",
          "email",
          "orcid",
          "packageVersion",
          "lastModified",
          "license",
          "genotypeData",
          "format",
          "genoFile",
          "genoFileChkSum",
          "snpFile",
          "snpFileChkSum",
          "indFile",
          "indFileChkSum",
          "snpSet",
          "jannoFile",
          "jannoFileChkSum",
          "sequencingSourceFile",
          "sequencingSourceFileChkSum",
          "bibFile",
          "bibFileChkSum",
          "readmeFile",
          "changelogFile"
         ]

packagesToPackageInfos :: (MonadThrow m) => Bool -> [PoseidonPackage] -> m [PackageInfo]
packagesToPackageInfos withBaseDir pacs = do
    forM pacs $ \pac -> do
        isLatest <- isLatestInCollection pacs pac
        let gFiles = case genotypeFileSpec . posPacGenotypeData $ pac of
                GenotypeEigenstrat f1 _ f2 _ f3 _ -> [f1, f2, f3]
                GenotypePlink      f1 _ f2 _ f3 _ -> [f1, f2, f3]
                GenotypeVCF        f1 _           -> [f1]
        return $ PackageInfo {
            pPac           = posPacNameAndVersion pac,
            pIsLatest      = isLatest,
            pPosVersion    = asVersion $ posPacPoseidonVersion pac,
            pDescription   = posPacDescription pac,
            pLastModified  = posPacLastModified pac,
            pNrIndividuals = (length . getJannoRowsFromPac) pac,
            pContributors  = posPacContributor pac,
            pGenotypeFiles = gFiles,
            pBaseDir       = if withBaseDir then Just (posPacBaseDir pac) else Nothing,
            pJannoFile     = posPacJannoFile pac,
            pSeqSourceFile = posPacSeqSourceFile pac,
            pBibFile       = posPacBibFile pac,
            pReadmeFile    = posPacReadmeFile pac,
            pChangelogFile = posPacChangelogFile pac
        }

getAllGroupInfo :: (MonadThrow m) => [PoseidonPackage] -> m [GroupInfo]
getAllGroupInfo packages = do
    let individualInfoUnnested = do
            pac <- packages
            jannoRow <- getJannoRowsFromPac pac
            let groups = getListColumn . jGroupName $ jannoRow
            [(g, makePacNameAndVersion pac) | g <- groups]
    -- loop over pairs of groups and pacNames
    forM ((group . sort) individualInfoUnnested) $ \group_ -> do
        let groupName   = show . head . map fst $ group_
            groupPac    = head . map snd $ group_
            groupNrInds = length group_
        isLatest <- isLatestInCollection (map makePacNameAndVersion packages) groupPac
        return $ GroupInfo groupName groupPac isLatest groupNrInds

getJointIndividualInfo :: (MonadThrow m) => [PoseidonPackage] -> m IndividualInfoCollection
getJointIndividualInfo packages = do
    indInfoLatestPairs <- forM packages $ \pac -> do
        isLatest <- isLatestInCollection packages pac
        forM (getJannoRowsFromPac pac) $ \jannoRow -> do
            let indInfo = IndividualInfo
                    (show . jPoseidonID $ jannoRow)
                    ((map show . getListColumn . jGroupName) jannoRow)
                    (makePacNameAndVersion pac)
            return (indInfo, isLatest)
    return (map fst . concat $ indInfoLatestPairs, map snd . concat $ indInfoLatestPairs)


getExtendedIndividualInfo :: (MonadThrow m) => [PoseidonPackage] -> AddColSpec -> m [ExtendedIndividualInfo]
getExtendedIndividualInfo allPackages addJannoColSpec = sequence $ do -- list monad
    pac <- allPackages -- outer loop (automatically concatenating over inner loops)
    jannoRow <- getJannoRowsFromPac pac -- inner loop
    let name = show $ jPoseidonID jannoRow
        groups = map show $ getListColumn . jGroupName $ jannoRow
        colNames = case addJannoColSpec of
            AddColAll    -> map T.pack jannoHeaderString \\ ["Poseidon_ID", "Group_Name"] -- Nothing means all Janno columns
                                                                          -- except for these two which are already explicit
            AddColList c -> c
        -- additionalColumnEntries = [(k, Bchs.unpack <$> toNamedRecord jannoRow HM.!? Bchs.pack k) | k <- colNames]
        additionalColumnEntries = [
              (T.unpack k, T.unpack . TE.decodeUtf8 <$> HM.lookup (TE.encodeUtf8 k) (toNamedRecord jannoRow))
            | k <- colNames
            ]
    isLatest <- isLatestInCollection allPackages pac -- this lives in monad m
    -- double-return for m and then list.
    return . return $ ExtendedIndividualInfo name groups (makePacNameAndVersion pac) isLatest additionalColumnEntries

-- | Filter packages such that only packages with individuals covered by the given EntitySpec are returned
filterToRelevantPackages :: (MonadThrow m) => (EntitySpec a) => [a] -> [PoseidonPackage] -> m [PoseidonPackage]
filterToRelevantPackages entities packages = do
    indInfoCollection <- getJointIndividualInfo packages
    relevantPacs <- determineRelevantPackages entities indInfoCollection
    return $ filter (\p -> makePacNameAndVersion p `elem` relevantPacs) packages

getBibliographyInfo :: (MonadThrow m) => [PoseidonPackage] -> AddColSpec -> m [BibliographyInfo]
getBibliographyInfo allPackages addColSpec = do
    allLatestPacs <- filterM (isLatestInCollection allPackages) allPackages
    -- we use only latest packages for this particular feature, otherwise interpretability gets weird.
    let allBibEntries = nub . sortOn bibEntryId . concatMap posPacBib $ allLatestPacs
    let jointJanno = getJannoRows $ getJointJanno allLatestPacs
    forM allBibEntries $ \(BibEntry _ bibId bibFields) -> do
        let nrSamples = length $ do -- list monad over samples
                jannoRow <- jointJanno
                let bibKeys = case jPublication jannoRow of
                        Nothing -> []
                        Just jannoPubList -> map (\(JannoPublication p) -> T.unpack p) $ getListColumn jannoPubList
                True <- return $ bibId `elem` bibKeys
                return ()
        let addBibEntries = case addColSpec of
                -- with "all" we include all existing additional bib-entries except for the canonical ones that we anyway look up.
                AddColAll -> [(k, Just v) | (k, v) <- bibFields, k `notElem` ["title", "author", "year", "journal", "doi"]]
                -- with a selecton of colNames we just query the bib-fields for those exact fields.
                AddColList colNames -> [(T.unpack colName, T.unpack colName `lookup` bibFields) | colName <- colNames]
        return $ BibliographyInfo nrSamples bibId ("title" `lookup` bibFields)
            ("author" `lookup` bibFields) ("year" `lookup` bibFields) ("journal" `lookup` bibFields)
            ("doi" `lookup` bibFields) addBibEntries


