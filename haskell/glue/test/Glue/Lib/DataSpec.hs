module Glue.Lib.DataSpec (spec) where

import Data.List (nub)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Glue.Compile (compile)
import Glue.Eval (Eval, eval, runEval)
import Glue.IR (IR (..))
import Glue.Lib.Bool (bool)
import Glue.Lib.Builtin (builtin)
import Glue.Lib.Collections (collections)
import Glue.Lib.Data (dataModule)
import Glue.Lib.List qualified as L
import Glue.Lib.Math.Arithmetic (arithmetic)
import Glue.Lib.Module (moduleModule)
import Glue.Module (ModuleInfo (..), envFromModules)
import Glue.Module.Registration (buildRegistry, registerModules)
import Glue.Parse (parseGlue)
import Glue.Runtime (Runtime (..))
import Test.Hspec

readIR :: T.Text -> IO (IR Eval)
readIR = either (fail . show) (pure . compile) . parseGlue

spec :: Spec
spec = describe "shared Glue contracts" do
    let modules = [builtin, bool, dataModule, L.list, collections]
        names = ["builtin", "bool", "data", "list", "collections", "test"]
        root = envFromModules (arithmetic : moduleModule : modules)
    it "registers each public name once" do
        let exported = concatMap exports modules
        nub exported `shouldBe` exported
    wrappers <- runIO $ traverse (\n -> T.readFile ("../../glue/lib/" <> n <> ".glue") >>= readIR) names
    registry <- runIO $ either (fail . show) pure $ buildRegistry wrappers >>= flip registerModules modules
    let start = Runtime (envFromModules [moduleModule, arithmetic]) [] registry M.empty root
        imports = map (\n -> List [Symbol "import", Symbol (T.pack n)]) names
    ready <- runIO $ runEval (mapM eval imports) start >>= either (fail . show) (pure . snd)
    it "propagates a failing Glue assertion" do
        expression <- readIR "(test \"deliberate failure\" (lambda () (assert-equal 1 2)))"
        result <- runEval (eval expression) ready
        case result of
            Left err -> show err `shouldContain` "test-failure"
            Right _ -> expectationFailure "The assertion unexpectedly passed"
    mapM_ (suite ready) ["data", "list", "collections"]
  where
    suite runtime name = describe name do
        rows <- runIO $ T.lines <$> T.readFile ("../../glue/test/contract/" <> name <> ".glue")
        it "discovers contract cases" $ rows `shouldSatisfy` (not . null)
        mapM_ (exampleRow runtime) rows
    exampleRow runtime source = do
        row <- runIO $ readIR source
        case row of
            List [Symbol label, expression] -> it (T.unpack label) do
                result <- runEval (eval expression) runtime
                case result of
                    Left err -> expectationFailure $ show err
                    Right (value, _) -> value `shouldBe` Bool True
            _ -> it "rejects malformed contract rows" $ expectationFailure $ show row
