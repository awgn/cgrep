module Main (main) where

import CmdOptionsTypeSpec (cmdOptionsTypeTests)
import ContextFilterSpec (contextFilterTests)
import LanguageTestParsersSpec (languageTestParsersTests)
import ParserTokenAtomSpec (parserTokenAtomTests)
import PropertySpec (propertyTests)
import SemanticTestFilterSpec (semanticTestFilterTests)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
    defaultMain $
        testGroup
            "cgrep corner-case regression suite"
            [ cmdOptionsTypeTests
            , contextFilterTests
            , parserTokenAtomTests
            , semanticTestFilterTests
            , languageTestParsersTests
            , propertyTests
            ]
