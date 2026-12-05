module TestRetry (defaultMainWithRetry) where

import qualified Data.IntMap.Strict as IntMap
import GHC.Conc (readTVarIO)

import Test.Tasty (TestTree, defaultMainWithIngredients)
import Test.Tasty.Ingredients.Basic (consoleTestReporter, listingTests, testsNames)
import Test.Tasty.Options (lookupOption, setOption)
import qualified Test.Tasty.Patterns.Types as Pattern
import Test.Tasty.Runners
    ( Ingredient(..), Status(..), TestPattern(..), ingredientOptions
    , launchTestTree, resultSuccessful, tryIngredients )

defaultMainWithRetry :: TestTree -> IO ()
defaultMainWithRetry = defaultMainWithIngredients [listingTests, retryingReporter]

retryingReporter :: Ingredient
retryingReporter = case consoleTestReporter of
    TestReporter _ report -> TestManager (ingredientOptions consoleTestReporter) $ \opts tree -> do
      reportStatuses <- report opts tree
      return $ do
        (passed, results) <- launchTestTree opts tree $ \statuses -> do
          reportTime <- reportStatuses statuses
          results <- mapM readTVarIO (IntMap.elems statuses)
          return $ \elapsed -> do
            passed <- reportTime elapsed
            return (passed, results)
        let names = testsNames opts tree
            finished = [result | Done result <- results]
            failed = [name | (name, result) <- zip names finished, not (resultSuccessful result)]
        -- Quiet mode can stop after the first failure with tests still pending.
        -- Require a complete first pass before using the retry as the result.
        case failed of
          _ : _ | not passed && length finished == length names -> do
            -- Keep the original selection. Tasty also includes predecessors
            -- when a failed test belongs to a sequential group.
            let TestPattern original = lookupOption opts
                onlyFailed = foldr1 Pattern.Or (map exactName failed)
                selection = TestPattern (Just (maybe onlyFailed (`Pattern.And` onlyFailed) original))
            case tryIngredients [consoleTestReporter] (setOption selection opts) tree of
              Just retry -> do
                putStrLn $ "::warning::Retrying " ++ show (length failed) ++ " failed test(s) once"
                retry
              Nothing -> return False
          _ -> return passed
    reporter -> reporter
  where
    exactName name = Pattern.EQ (Pattern.Field (Pattern.IntLit 0)) (Pattern.StringLit name)
