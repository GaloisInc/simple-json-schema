module Main where

import Data.Text(Text)
import Data.Text qualified as Text
import Data.Text.Encoding.Error(UnicodeException)
import Data.Map qualified as Map
import Control.Exception
import Control.Monad(when,unless,foldM)
import SimpleGetOpt
import System.Exit
import System.IO
import AlexTools
import ParserUtils(ParseError(..))
import Resolve
import JSON.Parser qualified as JSP
import JSON.AesonParser qualified as JS
import PP
import Validate


main :: IO ()
main =
  do
    opts <- getOpts defaultOptions options
    when (optShowHelp opts)
      do dumpUsage options
         exitSuccess
    schemaFile <-
      case optSchema opts of
        Nothing -> reportUsageError options ["No schema was provided."]
        Just s  -> pure s

    (errs, mbRoot, ds) <- parseSpecAndDeps schemaFile (optEntry opts)
      `catch` \(_ :: IOException) ->
        do hPutStrLn stderr ("Cannot read file " ++ show schemaFile)
           exitFailure
    when (optDebugPP opts) (print (vcat (map pp (Map.elems ds))))
    case (errs, mbRoot) of
      ([], Just e) ->
        case optValidate opts of
          [] -> putStrLn "Schema file is OK"
          fs ->
            do
              good <- foldM validateFile True fs
              unless good exitFailure
            where
            showErrors es =
              do
                putStrLn "  [ERRORS]"
                hPrint stderr (nest 2 (vcat es))

            validateFile ok f =
              do
                putStr f
                hFlush stdout
                js <- if optAesonParser opts
                        then JS.parseFromFile f
                        else JSP.parseJSON f
                case validateDecl ds e js of
                  [] -> putStrLn "  [OK]" >> pure ok
                  es  -> showErrors (map pp es) >> pure False
              `catches` [
                Handler \(p :: ParseError)  -> showErrors [ pp p ] >> pure False,
                Handler \(ex :: IOException) -> showErrors [ "Cannot read file" <+> text (show f), text (show ex) ] >> pure False
              ]

                 
      _  ->
        do
          mapM_ (hPrint stderr . pp) errs
          case mbRoot of
            Nothing -> hPutStrLn stderr "Undefined entry point"
            Just _ -> pure ()
          exitFailure
      
  `catches` [
    Handler \(p :: ParseError) ->
      do
        hPrint stderr (pp p)
        exitFailure,
    Handler \(BadImport srcRange file _err) ->
      do
        hPutStrLn stderr (prettySourcePosLong (sourceFrom srcRange) ++ ": Cannot read from file " ++ show file)
        exitFailure,
    Handler \(p :: JSP.ParseError) ->
      do
        hPrint stderr p
        exitFailure,
    Handler \(p :: UnicodeException) ->
      do
        hPrint stderr p
        exitFailure

  ]

data Options = Options {
  optValidate :: [FilePath],
  optShowHelp :: Bool,
  optDebugPP  :: Bool,
  optSchema   :: Maybe FilePath,
  optEntry    :: Maybe Text,
  optAesonParser :: Bool
}

defaultOptions :: Options
defaultOptions = Options {
  optValidate = [],
  optShowHelp = False,
  optDebugPP  = False,
  optSchema   = Nothing,
  optEntry    = Nothing,
  optAesonParser = False
}

options :: OptSpec Options
options = optSpec {
  progDescription = [ "A tool for specifying and validating JSON schemas." ],
  progOptions = [
    Option [] ["validate"]
    "Validate the given JSON file"
    $ ReqArg "FILE" \s o -> Right o { optValidate = s : optValidate o },

    Option [] ["entry"]
    "Specify the root declaration of the schema."
    $ ReqArg "IDENT" \s o ->
      case optEntry o of
        Nothing -> Right o { optEntry = Just (Text.pack s) }
        Just _  -> Left "Multiple `entry` flags",

    Option [] ["dbg-pp"]
    "Pretty print the parsed schema."
    $ NoArg \o -> Right o { optDebugPP = True },

    Option [] ["fast"]
    "Use a fast JSON parser, that reports no location information."
    $ NoArg \o -> Right o { optAesonParser = True },
      
    Option [] ["help"]
    "Show this help"
    $ NoArg \o -> Right o { optShowHelp = True }
  ],
  progParamDocs =
    [ ("FILE", "Schema to use for validation") ],

  progParams = \s o ->
    case optSchema o of
      Nothing -> Right o { optSchema = Just s }
      Just _  -> Left "The tool expects a single schema file."
}


