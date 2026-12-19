module CmdOptionsTypeSpec (cmdOptionsTypeTests) where

import CGrep.FileType (FileType (..), readTypeList, selectFileTypes)
import CGrep.Search (
    matchFileEntry,
    mkFileKindMask,
    mkFileTypeMask,
    selectExplicitTasks,
    startSearch,
 )
import CmdOptions (parserInfo)
import Config (Config (..), defaultConfig)
import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad.Trans.Reader (runReaderT)
import Data.Maybe (isJust)
import Options (Options (..), defaultOptions)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import Reader (Env (..))
import System.OsPath (unsafeEncodeUtf)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

parseArgs :: [String] -> Either String Options
parseArgs args =
    case execParserPure defaultPrefs parserInfo args of
        Success o -> Right o
        Failure f -> Left (show f)
        CompletionInvoked _ -> Left "unexpected completion invocation"

cmdOptionsTypeTests :: TestTree
cmdOptionsTypeTests =
    testGroup
        "CLI --type / --native parsing, config override & file selection"
        [ testCase "`--type Rust hello` parses Rust as type_filter and hello as pattern (not --native)" $ do
            case parseArgs ["--type", "Rust", "hello"] of
                Left err -> assertFailure err
                Right opt -> do
                    nativeType opt @?= False
                    type_filter opt @?= ["Rust"]
                    others opt @?= ["hello"]
        , testCase "`--type=Rust hello` parses identically to space-separated `--type Rust hello`" $ do
            case parseArgs ["--type=Rust", "hello"] of
                Left err -> assertFailure err
                Right opt -> do
                    nativeType opt @?= False
                    type_filter opt @?= ["Rust"]
                    others opt @?= ["hello"]
        , testCase "`--type` can be repeated multiple times on the command line" $ do
            case parseArgs ["--type", "Rust", "--type", "Haskell", "--type=Cpp", "-r", "hello", "test/"] of
                Left err -> assertFailure err
                Right opt -> do
                    nativeType opt @?= False
                    type_filter opt @?= ["Rust", "Haskell", "Cpp"]
                    recursive opt @?= True
                    others opt @?= ["hello", "test/"]
        , testCase "`--native` still enables native-type token filtering without colliding with `--type`" $ do
            case parseArgs ["--native", "--type", "C", "int", "test/test.c"] of
                Left err -> assertFailure err
                Right opt -> do
                    nativeType opt @?= True
                    type_filter opt @?= ["C"]
                    others opt @?= ["int", "test/test.c"]
        , testCase "`selectFileTypes` uses config file types when `--type` is not passed" $ do
            selectFileTypes [C, Cpp, Haskell] [] @?= [C, Cpp, Haskell]
            selectFileTypes [] [] @?= []
        , testCase "`selectFileTypes` ignores config file types when `--type` is specified" $ do
            selectFileTypes [C, Cpp, Haskell] ["Rust"] @?= [Rust]
            selectFileTypes [C, Cpp, Haskell] ["Rust", "Go"] @?= [Rust, Go]
            selectFileTypes [] ["Rust", "Haskell"] @?= [Rust, Haskell]
        , testCase "`readTypeList` rejects legacy `+` and `-` prefixes and unknown types" $ do
            rPlus <- try (mapM_ evaluate (readTypeList ["+Rust"])) :: IO (Either ErrorCall ())
            rMinus <- try (mapM_ evaluate (readTypeList ["-Rust"])) :: IO (Either ErrorCall ())
            rBad <- try (mapM_ evaluate (readTypeList ["NoSuchLang"])) :: IO (Either ErrorCall ())
            assertBool "+Rust must be rejected" $ case rPlus of Left _ -> True; Right _ -> False
            assertBool "-Rust must be rejected" $ case rMinus of Left _ -> True; Right _ -> False
            assertBool "NoSuchLang must be rejected" $ case rBad of Left _ -> True; Right _ -> False
        , testCase "`matchFileEntry` and `selectExplicitTasks` filter strictly by specified `--type`s" $ do
            let types = selectFileTypes [C, Cpp] ["Rust", "Haskell"]
                ftMask = mkFileTypeMask types
                fkMask = mkFileKindMask []
                opt = defaultOptions{type_filter = ["Rust", "Haskell"]}
                allPaths = map unsafeEncodeUtf ["test/test.rs", "test/test.hs", "test/test.c", "test/test.utf8"]
            assertBool "Rust matches" (isJust $ matchFileEntry opt ftMask fkMask True (unsafeEncodeUtf "test.rs"))
            assertBool "Haskell matches" (isJust $ matchFileEntry opt ftMask fkMask True (unsafeEncodeUtf "test.hs"))
            assertBool "C excluded (config ignored)" (not . isJust $ matchFileEntry opt ftMask fkMask True (unsafeEncodeUtf "test.c"))
            let selected = map fst (selectExplicitTasks opt ftMask fkMask allPaths)
            selected @?= map unsafeEncodeUtf ["test/test.rs", "test/test.hs"]
        , testCase "`selectExplicitTasks` keeps explicit files unfiltered when `--type` and `--kind` are omitted" $ do
            let ftMask = mkFileTypeMask [Rust]
                fkMask = mkFileKindMask []
                paths = map unsafeEncodeUtf ["test/test.c", "test/test.utf8"]
                selected = map fst (selectExplicitTasks defaultOptions ftMask fkMask paths)
            selected @?= paths
        , testCase "Recursive `startSearch` on flat directory `test/` with `--type Rust` terminates without worker deadlock" $ do
            let conf = defaultConfig{configFileTypes = [C, Cpp, Haskell]}
                opt = defaultOptions{recursive = True, type_filter = ["Rust"], null_output = True}
                types = selectFileTypes (configFileTypes conf) (type_filter opt)
            res <-
                timeout 5000000 $
                    runReaderT (startSearch [unsafeEncodeUtf "test"] ["compute"] types [] True) (Env conf opt)
            assertBool "startSearch on flat directory must not deadlock" (isJust res)
        ]
