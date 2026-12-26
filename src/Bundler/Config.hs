module Bundler.Config
  ( Config (..),
    EmbedPosition (..),
    FormatMode (..),
    GhcSource (..),
    MinifyOptions (..),
    TreeShakeOptions (..),
    anyMinify,
    anyTreeShake,
    noMinify,
    noTreeShake,
    configParserInfo,
    parserPrefs,
    parseConfigFromArgs,
  )
where

import Data.Char (isDigit)
import Data.Version (showVersion)
import Options.Applicative
import Options.Applicative.Help.Pretty (Doc, pretty, vsep)
import Paths_bundler_hs (version)

data Config = Config
  { -- | The user's source file to bundle.
    cfgInput :: FilePath,
    -- | Roots under which local library modules are looked up
    -- (@--lib DIR@, repeatable). An import @A.B.C@ is expanded iff
    -- @DIR/A/B/C.hs@ exists under one of these.
    cfgLibDirs :: [FilePath],
    -- | CPP macros defined while evaluating the @#@ directives of local
    -- library modules (@-D NAME[=VALUE]@, repeatable). These take
    -- precedence over a project's @cpp-options@.
    cfgDefines :: [(String, String)],
    -- | How the compiler the bundle is built for is determined.
    cfgGhc :: GhcSource,
    -- | Optional external command implementing the rename protocol
    -- (@--rename-cmd CMD@).
    cfgRenameCmd :: Maybe String,
    -- | How the finished bundle is formatted before printing.
    cfgFormat :: FormatMode,
    -- | Which sections of the bundle are minified (after formatting).
    cfgMinify :: MinifyOptions,
    -- | Which sections of the bundle unreachable declarations are dropped
    -- from.
    cfgTreeShake :: TreeShakeOptions,
    -- | Where the expanded library code goes relative to the user's own
    -- declarations.
    cfgEmbedPosition :: EmbedPosition
  }
  deriving (Show)

-- | Where the target compiler's version and Prelude come from.
data GhcSource
  = -- | Ask the @ghc@ on @PATH@ (the default).
    GhcOnPath
  | -- | Ask this executable (@--ghc PATH@).
    GhcExecutable FilePath
  | -- | Ask nobody (@--ghc-version VERSION@): the version components, most
    -- significant first, with the built-in Prelude names.
    GhcVersion [Int]
  deriving (Show)

-- | Placement of expanded library modules in the bundle. Haskell is
-- order-independent at the top level, so this is purely cosmetic.
data EmbedPosition
  = -- | Library code after the user's declarations (the default: your own
    -- code stays at the top of the submission).
    EmbedAfter
  | -- | Library code before the user's declarations, dependency-first.
    EmbedBefore
  deriving (Show)

-- | What happens to the bundle after assembly.
data FormatMode
  = -- | Builtin hindent (the default): every line break is re-decided, so
    -- the GHC pretty-printer's layout never leaks into the output.
    FormatBuiltin
  | -- | Pipe through an external command (stdin to stdout), e.g.
    -- @--format-cmd \'ormolu --stdin-input-file Bundle.hs\'@.
    FormatCmd String
  | -- | Emit the raw pretty-printer output (@--no-format@).
    FormatNone
  deriving (Show)

-- | Which sections of the bundle are minified. Applied after the
-- formatting stage, so non-minified sections keep their formatting; the
-- usual choice is minifying only the expanded library code.
data MinifyOptions = MinifyOptions
  { -- | Expanded library code: one layout-free line per declaration.
    moLib :: Bool,
    -- | Your own file's declarations.
    moApp :: Bool,
    -- | The import section.
    moImports :: Bool,
    -- | Combine all LANGUAGE pragmas into a single line.
    moPragmas :: Bool
  }
  deriving (Show)

-- | Which sections of the bundle tree shaking applies to. Reachability is
-- computed over the whole bundle either way; these only say whose dead
-- declarations are allowed to go.
data TreeShakeOptions = TreeShakeOptions
  { -- | Expanded library modules: keep only what your code reaches.
    tsLib :: Bool,
    -- | Your own file: keep only what its exports (or @main@) reach.
    tsApp :: Bool
  }
  deriving (Show)

noTreeShake :: TreeShakeOptions
noTreeShake = TreeShakeOptions False False

anyTreeShake :: TreeShakeOptions -> Bool
anyTreeShake o = tsLib o || tsApp o

noMinify :: MinifyOptions
noMinify = MinifyOptions False False False False

anyMinify :: MinifyOptions -> Bool
anyMinify o = moLib o || moApp o || moImports o || moPragmas o

configParser :: Parser Config
configParser =
  Config
    <$> strArgument
      ( metavar "FILE"
          <> help "Haskell source file to bundle"
      )
    <*> many
      ( strOption
          ( long "lib"
              <> metavar "DIR"
              <> help "Directory of local library modules to expand (repeatable)"
          )
      )
    <*> many
      ( option
          readDefine
          ( short 'D'
              <> long "define"
              <> metavar "NAME[=VALUE]"
              <> help "Define a CPP macro for the library modules' # directives (repeatable)"
          )
      )
    <*> ghcSource
    <*> optional
      ( strOption
          ( long "rename-cmd"
              <> metavar "CMD"
              <> help "External command deciding renamed names (protocol at the bottom of this help)"
          )
      )
    <*> formatMode
    <*> minifyOptions
    <*> treeShakeOptions
    <*> option
      readEmbedPosition
      ( long "embed-position"
          <> metavar "POS"
          <> value EmbedAfter
          <> help "Where library code goes relative to your own: after (default) or before"
      )

-- | @NAME@ (defined as @1@, like the C preprocessor) or @NAME=VALUE@.
readDefine :: ReadM (String, String)
readDefine = eitherReader $ \s -> case break (== '=') s of
  ([], _) -> Left ("expected NAME or NAME=VALUE, got " <> show s)
  (name, '=' : v) -> Right (name, v)
  (name, _) -> Right (name, "1")

ghcSource :: Parser GhcSource
ghcSource =
  ( GhcExecutable
      <$> strOption
        ( long "ghc"
            <> metavar "PATH"
            <> help "GHC the bundle is built for: its version and Prelude are queried (default: ghc on PATH)"
        )
  )
    <|> ( GhcVersion
            <$> option
              readGhcVersion
              ( long "ghc-version"
                  <> metavar "VERSION"
                  <> help "Version of the GHC the bundle is built for, e.g. 9.8.4: faster, as no ghc is run"
              )
        )
    <|> pure GhcOnPath

-- | At least @MAJOR.MINOR@, which is what @__GLASGOW_HASKELL__@ is made of.
readGhcVersion :: ReadM [Int]
readGhcVersion = eitherReader $ \s -> case components s of
  parts@(_ : _ : _) | all isNumber parts -> Right (map read parts)
  _ -> Left ("expected a version like 9.8.4, got " <> show s)
  where
    isNumber part = not (null part) && all isDigit part
    components s = case break (== '.') s of
      (part, _ : rest) -> part : components rest
      (part, []) -> [part]

readEmbedPosition :: ReadM EmbedPosition
readEmbedPosition = eitherReader $ \s -> case s of
  "after" -> Right EmbedAfter
  "before" -> Right EmbedBefore
  _ -> Left ("expected 'after' or 'before', got " <> show s)

formatMode :: Parser FormatMode
formatMode =
  ( FormatCmd
      <$> strOption
        ( long "format-cmd"
            <> metavar "CMD"
            <> help
              "Format with a shell command (stdin to stdout)"
        )
  )
    <|> flag'
      FormatNone
      ( long "no-format"
          <> help "Emit the raw pretty-printer output without formatting"
      )
    <|> pure FormatBuiltin

minifyOptions :: Parser MinifyOptions
minifyOptions =
  combine
    <$> switch
      ( long "minify"
          <> help "Minify everything except your own file (shorthand)"
      )
    <*> switch
      ( long "minify-lib"
          <> help "Minify the expanded library code into one layout-free line (comments dropped)"
      )
    <*> switch
      ( long "minify-app"
          <> help "Minify your own file's declarations too"
      )
    <*> switch
      ( long "minify-import"
          <> help "Minify the import section into one line"
      )
    <*> switch
      ( long "minify-language-extensions"
          <> help "Combine all LANGUAGE pragmas into a single {-# LANGUAGE A, B, ... #-} line"
      )
  where
    combine everything lib app imports pragmas
      | everything = MinifyOptions True app True True
      | otherwise = MinifyOptions lib app imports pragmas

treeShakeOptions :: Parser TreeShakeOptions
treeShakeOptions =
  combine
    <$> switch
      ( long "tree-shake"
          <> help "Drop unreachable declarations everywhere (shorthand for the two below)"
      )
    <*> switch
      ( long "tree-shake-lib"
          <> help "Drop library declarations your code never reaches"
      )
    <*> switch
      ( long "tree-shake-app"
          <> help "Drop your own declarations that your exports (or main) never reach"
      )
  where
    combine everything lib app =
      TreeShakeOptions (everything || lib) (everything || app)

configParserInfo :: ParserInfo Config
configParserInfo =
  info
    (configParser <**> helper <**> versioner)
    ( fullDesc
        <> progDesc "Expand local library imports into one self-contained Haskell file on stdout"
        <> header "bundler-hs - Haskell source bundler for competitive programming"
        <> footerDoc (Just footerNotes)
    )

versioner :: Parser (a -> a)
versioner =
  infoOption
    ("bundler-hs " <> showVersion version)
    (long "version" <> short 'v' <> help "Show version")

-- | Minification notes and the --rename-cmd protocols, shown at the bottom of --help. Keep the
-- rename part in sync with 'Bundler.RenameCmd.RenameQuery'.
footerNotes :: Doc
footerNotes =
  vsep
    ( map
        pretty
        [ "--rename-cmd is queried in lockstep via stdin/stdout, one line per name:",
          "",
          "    kind <TAB> module <TAB> name <TAB> default-suffix  ->  new-name",
          "",
          "  kind is value, type, con, field, op, or extmod.",
          "  `echo \"$name$suffix\"` reproduces the default behavior. The suffix comes",
          "  last because it is empty for a name the default rule leaves as it is.",
          "",
          "  Example script:",
          "",
          "    #!/bin/sh",
          "    tab=$(printf '\\t')",
          "    while IFS=\"$tab\" read -r kind mod name suffix; do",
          "      case \"$mod\" in",
          "        SuffixArray) printf '%sSA\\n' \"$name\" ;;",
          "        *)           printf '%s%s\\n' \"$name\" \"$suffix\" ;;",
          "      esac",
          "    done"
        ]
    )

-- | Parser preferences shared by the executable and the test harness:
-- optparse wraps at 80 columns by default, which is too narrow.
parserPrefs :: ParserPrefs
parserPrefs = prefs (columns 100)

-- | Parse a raw argument list (used by the test harness; the executable
-- uses 'configParserInfo' directly).
parseConfigFromArgs :: [String] -> Either String Config
parseConfigFromArgs args =
  case execParserPure parserPrefs configParserInfo args of
    Success cfg -> Right cfg
    Failure failure -> Left (fst (renderFailure failure "bundler-hs"))
    CompletionInvoked _ -> Left "unexpected completion invocation"
