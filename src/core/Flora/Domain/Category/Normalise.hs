module Flora.Domain.Category.Normalise where

import Data.List qualified as List
import Data.Maybe (isJust)
import Data.Text (Text)

normaliseCategory :: Text -> Maybe Text
normaliseCategory string =
  if isJust $ List.find (\(_, name, _) -> name == string) floraCategories
    then Just string
    else case string of
      "Algorithm" -> Just "Algorithms"
      "Crypto" -> Just "Cryptography"
      ("CLI"; "TUI"; "Command Line"; "CommandLine") -> Just "CLI & TUI Development"
      ("Algebra"; "Arithmetic"; "Geometry"; "Graph"; "Graphs"; "Math") -> Just "Mathematics"
      ("Mathematics"; "Maths"; "Number Theory"; "Numeric"; "Numerical") -> Just "Mathematics"
      ("Numerics"; "Tropical Geometry"; "mathematics") -> Just "Mathematics"
      ("Parser Builder"; "Parser Combinators"; "Parser"; "ParserCombinators") -> Just "Parsers"
      ("Parsers"; "Parsing Text"; "Parsing") -> Just "Parsers"
      ("Network"; "Data Network"; "Network APIs"; "Network Control") -> Just "Network Development"
      ("NetworkAPI"; "NetworkAPIs"; "Networking") -> Just "Network Development"
      ("Web"; "Yesod"; "Javascript"; "OpenAPI"; "Snap"; "Servant") -> Just "Web Development"
      ("Servant Web"; "Web development"; "Happstack"; "Semantic Web") -> Just "Web Development"
      ("Optics"; "Lens") -> Just "Lenses"
      ("Conduit"; "Streamly"; "Pipes") -> Just "Streaming"
      ("Monad"; "MonadIO"; "Transformers"; "Monad Transformers"; "Mtl") -> Just "Monads"
      ("User interfaces"; "User interface"; "UserInterface"; "UI"; "User Interfaces") -> Just "GUI"
      "graphics" -> Just "Graphics"
      ("Code Generation"; "Elm"; "Erlang"; "Foreign binding"; "Foreign"; "JVM") -> Just "FFI"
      ("Java"; "Jvm"; "PHP"; "TypeScript"; "language") -> Just "FFI"
      "Types" -> Just "Type System"
      ("QuickCheck"; "Test"; "Validity") -> Just "Testing"
      ("Algorithmic Music Composition"; "Automatic Music Generation"; "Sound") -> Just "Audio"
      "Music" -> Just "Audio"
      ("Zip"; "ZLib"; "Tar") -> Just "Compression"
      ("Cloud"; "Google"; "AWS") -> Just "Cloud Computing"
      ("Compilers/Interpreters"; "Interpreters"; "Compiler") -> Just "Compilers and Interpreters"
      "DSL" -> Just "Compilers and Interpreters"
      ("Database"; "PostgreSQL") -> Just "Databases"
      ("NLP"; "Japanese Natural Language Processing") -> Just "Natural Language Processing"
      ("Natural Language"; "Natural Language Processing") -> Just "Natural Language Processing"
      ("Stemming"; "Natural-language-processing") -> Just "Natural Language Processing"
      "Containers" -> Just "Data Structures"
      ("Game"; "Game Engine") -> Just "Game Development"
      "Concurrent" -> Just "Concurrency"
      "Parallel" -> Just "Parallelism"
      "Distributed Computing" -> Just "Distributed Systems & Computation"
      ("Filesystem"; "system"; "System"; "SYstem"; "Embedded") -> Just "Systems Programming"
      "Distribution" -> Just "Package Distribution"
      ("Debug"; "Tracing"; "OpenTelemetry"; "Metrics") -> Just "Debugging"
      ("Regex"; "text"; "Text") -> Just "Text Processing"
      _ -> Nothing

floraCategories :: [(Text, Text, Text)]
floraCategories =
  [ ("algorithms", "Algorithms", "Algorithms implemented in Haskell, like sorting, searching")
  , ("audio", "Audio", "Process digital signal, make music")
  , ("bioinformatics", "Bioinformatics", "Methods and software for the analysis of biological data")
  , ("cloud", "Cloud Computing", "Bindings to Cloud Computing platforms")
  , ("command-line", "CLI & TUI tooling", "Libraries to develop command-line interfaces")
  , ("compilers-interpreters", "Compilers and Interpreters", "Tooling to create compilers and interpreters")
  , ("compression", "Data compression", "Reducing the size of things")
  , ("concurrency", "Concurrency", "Concurrent programming techniques and tools")
  , ("cryptography", "Cryptography", "Algorithms for encrypting and hashing data")
  , ("data-structures", "Data Structures", "Data structures, whether purely functional or mutable")
  , ("databases", "Databases", "Database drivers and interfaces")
  , ("debugging", "Debugging", "Observe the behaviour of your code with tracing, logging, and telemetry.")
  , ("development", "Development", "Development helpers, integration with other languages")
  , ("distributed", "Distributed Systems & Computation", "Tooling and techniques for writing distributed systems")
  , ("distribution", "Package Distribution", "Building, Packaging and Distributing software in Haskell")
  , ("ffi", "FFI", "Working with other languages and generating bindings")
  , ("frp", "FRP", "Functional Reactive Programming")
  , ("game-dev", "Game Development", "Libraries used for game development")
  , ("generics", "Generics", "Working with Haskell's Generics mechanism")
  , ("graphics", "Graphics", "Programming the system's rendering APIs")
  , ("gui", "GUI", "Creating graphical user interfaces")
  , ("hardware", "Hardware", "Digital circuit description and hardware interfacing")
  , ("json", "JSON", "Parsing, producing and manipulating JSON")
  , ("lenses", "Lenses", "Functional references such as Lenses, Folds and Traversals")
  , ("maths", "Mathematics", "Numerical and Mathematical packages")
  , ("monads", "Monads", "Effectful sequential computations")
  , ("network", "Network Development", "Connection pools, DNS, HTTP, API clients and network protocols")
  , ("nlp", "Natural Language Processing", "Tooling to work with natural languages")
  , ("parallelism", "Parallelism", "Parallel programming")
  , ("parser-implementations", "Parser Implementations", "Parsing data formats")
  , ("parsers", "Parsers", "Parser generators, combinators and tools to help with parsing")
  , ("physics", "Physics", "The study of matter, its consituents, motion, and behaviour")
  , ("prelude", "Prelude", "Libraries that provide default imports")
  , ("profiling", "Profiling", "Measure the performance of your programs")
  , ("streaming", "Streaming", "Data streaming for continuous processing")
  , ("system", "Systems Programming", "Programming and communicating with the Operating System")
  , ("template-haskell", "Template Haskell", "Metaprogramming with Template Haskell")
  , ("testing", "Testing", "Test frameworks")
  , ("text-processing", "Text Processing", "Regular expressions, Unicode, Input validation")
  , ("type-system", "Type System", "Enhancing the Haskell type system")
  , ("web", "Web Development", "Programming for the web")
  , ("xml", "XML", "Libraries to consume and produce XML documents")
  ]
