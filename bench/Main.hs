{-# LANGUAGE OverloadedStrings #-}
module Main where

import           Control.DeepSeq                 (force)
import           Control.Exception               (bracket, evaluate, finally, throwIO)
import           Control.Monad                   (forM, forM_, unless)
import           Data.IORef                      (IORef, atomicModifyIORef', newIORef)
import qualified Data.Set                        as S
import qualified Data.ByteString.Lazy            as B
import qualified Data.Text.Lazy                  as T
import qualified Data.Text.Lazy.IO               as T
import           Data.UUID.V4                    (nextRandom)
import           Criterion.Main
import           System.Directory                (createDirectoryIfMissing,
                                                  getTemporaryDirectory,
                                                  removeDirectoryRecursive)
import           System.FilePath                 ((</>))
import           Context
import           DuplicateElimination           (eliminateDuplicates, orderDefinitions)
import           PerformOperations               (linesSetOperation, operatorTools,
                                                  runSimpleDefinitions)
import           ExternalSort                    (extractAndSortFiles,
                                                  splitSortAndMerge)
import           ExpressionConversion           (complexToSimpleDefinitions)
import           SetData

main :: IO ()
main = withBenchmarkRoot $ \root -> do
   let fixtureRoot = root </> "fixtures"
   createDirectoryIfMissing True fixtureRoot
   sortFixtures <- prepareSortFixtures fixtureRoot
   evaluationFixtures <- prepareEvaluationFixtures fixtureRoot
   runCounter <- newIORef 0
   validateSortFixtures root runCounter sortFixtures
   defaultMain
      [ setOperationBenchmarks
      , sortingBenchmarks root runCounter sortFixtures
      , evaluationBenchmarks root runCounter evaluationFixtures
      ]

setOperationBenchmarks :: Benchmark
setOperationBenchmarks = bgroup "set-operations"
   [ sizeBenchmarks 1000
   , sizeBenchmarks 100000
   , sizeBenchmarks 1000000
   , skewedBenchmark
   ]

sizeBenchmarks :: Int -> Benchmark
sizeBenchmarks size = env (evaluate (force (makeSets size))) $ \ ~(left, disjoint, overlapping) ->
   bgroup (show size ++ "-lines")
      [ overlapBenchmarks "no-overlap" left disjoint
      , overlapBenchmarks "half-overlap" left overlapping
      , overlapBenchmarks "identical" left left
      ]

makeSets :: Int -> ([T.Text], [T.Text], [T.Text])
makeSets size =
   ( makeRange 0 size
   , makeRange size size
   , makeRange (size `div` 2) size
   )

skewedBenchmark :: Benchmark
skewedBenchmark = env (evaluate (force (makeRange 0 1000, makeRange 500 1000000))) $ \ ~(small, large) ->
   bgroup "skewed-1000-vs-1000000"
      [ operationBenchmarks small large ]

overlapBenchmarks :: String -> [T.Text] -> [T.Text] -> Benchmark
overlapBenchmarks label left right = bgroup label [operationBenchmarks left right]

operationBenchmarks :: [T.Text] -> [T.Text] -> Benchmark
operationBenchmarks left right = env (validateOperations left right) $ \ ~() -> bgroup "operators"
   [ oneOperation "intersection" And
   , oneOperation "union" Or
   , oneOperation "difference" Difference
   , oneOperation "symmetric-difference" SymmetricDifference
   ]
   where
      oneOperation label op = bench label $ nf (uncurry (linesSetOperation (operatorTools op))) (left, right)

sortingBenchmarks :: FilePath -> IORef Int -> [SortFixture] -> Benchmark
sortingBenchmarks root counter fixtures = bgroup "input-sort-and-deduplicate"
   [ bgroup "one-file" (map (oneFile root counter) fixtures)
   , bench "four-independent-files" $ perRunEnvWithCleanup
      (newRunDirectory root counter)
      (removeRunDirectory root)
      (\runId -> sortSeveralFiles root runId (take 4 fixtures))
   ]

oneFile :: FilePath -> IORef Int -> SortFixture -> Benchmark
oneFile root counter fixture = bench (fixtureName fixture) $ perRunEnvWithCleanup
   (newRunDirectory root counter)
   (removeRunDirectory root)
   (\runId -> sortOneFile root runId fixture)

sortOneFile :: FilePath -> Int -> SortFixture -> IO FilePath
sortOneFile root runId fixture = do
   ctx <- contextForRun root runId (sortFixtureBaseDir fixture)
   splitSortAndMerge ctx (fixtureFile fixture)

sortSeveralFiles :: FilePath -> Int -> [SortFixture] -> IO Int
sortSeveralFiles root runId fixtures = do
   let baseDir = case fixtures of
         firstFixture : _ -> sortFixtureBaseDir firstFixture
         [] -> error "sortSeveralFiles: expected at least one fixture"
   ctx <- contextForRun root runId baseDir
   results <- extractAndSortFiles ctx (map fixtureFile fixtures)
   pure (length results)

evaluationBenchmarks :: FilePath -> IORef Int -> EvaluationFixtures -> Benchmark
evaluationBenchmarks root counter fixtures = bgroup "definition-evaluation"
   [ evalBench "single-operation" (evaluationSingle fixtures) 5000
   , evalBench "nested-shared-dependency" (evaluationGraph fixtures) 40000
   , evalBench "32-independent-results" (evaluationIndependent fixtures) 360000
   , bench "32-duplicate-expressions" $ whnf
      (length . eliminateDuplicates . orderDefinitions . complexToSimpleDefinitions)
      duplicateExpressionDefinitions
   ]
   where
      evalBench label definitions expectedLines = bench label $ perRunEnvWithCleanup
         (newRunDirectory root counter)
         (removeRunDirectory root)
         (\runId -> evaluateDefinitions root runId fixtures definitions expectedLines)

duplicateExpressionDefinitions :: Definitions
duplicateExpressionDefinitions =
   [ Definition (T.pack ("duplicate-" ++ show index))
       (BinaryExpression Or (FileExpression "a.txt") (FileExpression "b.txt"))
   | index <- [(0 :: Int) .. 31]
   ]

evaluateDefinitions :: FilePath -> Int -> EvaluationFixtures -> SimpleDefinitions -> Int -> IO Int
evaluateDefinitions root runId fixtures definitions expectedLines = do
   ctx <- contextForRun root runId (evaluationDir fixtures)
   results <- runSimpleDefinitions ctx definitions (evaluationSortedFiles fixtures)
   counts <- forM results $ \(_, path) -> countLines path
   let total = sum counts
   if total == expectedLines
      then pure total
      else throwIO . userError $ "Expected " ++ show expectedLines ++ " evaluation lines, found " ++ show total

data SortFixture = SortFixture
   { fixtureName :: String
   , sortFixtureBaseDir :: FilePath
   , fixtureFile :: FilePath
   , fixtureExpectedLines :: Int
   }

data EvaluationFixtures = EvaluationFixtures
   { evaluationDir :: FilePath
   , evaluationSortedFiles :: [(FilePath, FilePath)]
   , evaluationSingle :: SimpleDefinitions
   , evaluationGraph :: SimpleDefinitions
   , evaluationIndependent :: SimpleDefinitions
   }

prepareSortFixtures :: FilePath -> IO [SortFixture]
prepareSortFixtures fixtureRoot = do
   let cases =
         [ ("1000-single-chunk", "small.txt", [0 .. 999], 1000, 12)
         , ("10000-reversed", "reversed.txt", reverse [0 .. 9999], 10000, 12)
         , ("10000-shuffled", "shuffled.txt", map (\i -> (i * 7919) `mod` 10000) [0 .. 9999], 10000, 12)
         , ("100000-shuffled-50-percent-duplicates", "shuffled-duplicates.txt"
           , map (\i -> (i * 7919) `mod` 100000 `div` 2) [0 .. 99999], 50000, 128)
         ]
   forM cases $ \(label, filename, indices, expected, width) -> do
      T.writeFile (fixtureRoot </> filename) . T.unlines $ map (paddedIndexWithWidth width) indices
      pure (SortFixture label fixtureRoot filename expected)

prepareEvaluationFixtures :: FilePath -> IO EvaluationFixtures
prepareEvaluationFixtures fixtureRoot = do
   let sourceFiles = ["a.txt", "b.txt", "c.txt", "d.txt"]
       sourceSets = [makeRange 0 10000, makeRange 5000 10000,
                     makeRange 10000 10000, makeRange 15000 10000]
   forM_ (zip sourceFiles sourceSets) $ \(filename, contents) ->
      T.writeFile (fixtureRoot </> filename) (T.unlines contents)
   let sortedFiles = [(filename, fixtureRoot </> filename) | filename <- sourceFiles]
       single = [SimpleDefinition "single"
          (SimpleBinaryExpression And (BaseFileExpression "a.txt") (BaseFileExpression "b.txt")) True]
       graph =
          [ SimpleDefinition "left" (SimpleBinaryExpression Or
              (BaseFileExpression "a.txt") (BaseFileExpression "b.txt")) True
          , SimpleDefinition "right" (SimpleBinaryExpression Difference
              (BaseFileExpression "c.txt") (BaseFileExpression "b.txt")) True
          , SimpleDefinition "shared-result" (SimpleBinaryExpression SymmetricDifference
              (BaseIdentifierExpression "left") (BaseIdentifierExpression "right")) True
          , SimpleDefinition "second-result" (SimpleBinaryExpression And
              (BaseIdentifierExpression "left") (BaseFileExpression "d.txt")) True
          ]
       independent =
          [ SimpleDefinition (T.pack ("result-" ++ show index))
              (SimpleBinaryExpression operator (BaseFileExpression left) (BaseFileExpression right)) True
          | index <- [0 .. 31]
          , let left = sourceFiles !! (index `mod` length sourceFiles)
          , let right = sourceFiles !! ((index + 1) `mod` length sourceFiles)
          , let operator = [And, Or, Difference, SymmetricDifference] !! (index `mod` 4)
          ]
   pure (EvaluationFixtures fixtureRoot sortedFiles single graph independent)

makeRange :: Int -> Int -> [T.Text]
makeRange start size = map paddedIndex [start .. start + size - 1]

paddedIndex :: Int -> T.Text
paddedIndex index = T.pack (replicate (12 - length digits) '0' ++ digits)
   where digits = show index

paddedIndexWithWidth :: Int -> Int -> T.Text
paddedIndexWithWidth width index =
   paddedIndex index `T.append` T.replicate (fromIntegral (max 0 (width - 12))) "x"

validateSortFixtures :: FilePath -> IORef Int -> [SortFixture] -> IO ()
validateSortFixtures root counter fixtures = forM_ fixtures $ \fixture -> do
   runId <- newRunDirectory root counter
   flip finally (removeRunDirectory root runId) $ do
      ctx <- contextForRun root runId (sortFixtureBaseDir fixture)
      result <- splitSortAndMerge ctx (fixtureFile fixture)
      source <- T.lines <$> T.readFile (sortFixtureBaseDir fixture </> fixtureFile fixture)
      actual <- T.readFile result
      let uniqueLines = S.toAscList (S.fromList source)
          expected = T.unlines uniqueLines
      unless (actual == expected) . throwIO . userError $
         "Input sorting benchmark produced an incorrect result for " ++ fixtureName fixture
      unless (length uniqueLines == fixtureExpectedLines fixture) . throwIO . userError $
         "Incorrect expected unique-line count for benchmark fixture " ++ fixtureName fixture

countLines :: FilePath -> IO Int
countLines path = fromIntegral . B.count 10 <$> B.readFile path

validateOperations :: [T.Text] -> [T.Text] -> IO ()
validateOperations left right = forM_ operators $ \op -> do
   let leftSet = S.fromList left
       rightSet = S.fromList right
       expected = case op of
          And -> S.intersection leftSet rightSet
          Or -> S.union leftSet rightSet
          Difference -> S.difference leftSet rightSet
          SymmetricDifference -> S.union (S.difference leftSet rightSet) (S.difference rightSet leftSet)
       actual = linesSetOperation (operatorTools op) left right
   if actual == S.toAscList expected
      then pure ()
      else throwIO . userError $ "Incorrect benchmark fixture result for " ++ show op
   where operators = [And, Or, Difference, SymmetricDifference]

newRunDirectory :: FilePath -> IORef Int -> IO Int
newRunDirectory root counter = do
   runId <- atomicModifyIORef' counter (\current -> (current + 1, current))
   createDirectoryIfMissing True (runDirectory root runId)
   pure runId

removeRunDirectory :: FilePath -> Int -> IO ()
removeRunDirectory root runId = removeDirectoryRecursive (runDirectory root runId)

contextForRun :: FilePath -> Int -> FilePath -> IO Context
contextForRun root runId baseDir = do
   let outputDir = runDirectory root runId </> "output"
       ctx = standardContext
          { cBaseDir = baseDir
          , cOutputDir = outputDir
          , cProcessingDir = outputDir </> "processing"
          , cBytesPerFileSplit = 64 * 1024
          }
   prepareContext ctx
   pure ctx

runDirectory :: FilePath -> Int -> FilePath
runDirectory root runId = root </> ("run-" ++ show runId)

withBenchmarkRoot :: (FilePath -> IO a) -> IO a
withBenchmarkRoot = bracket createRoot removeDirectoryRecursive
   where
      createRoot = do
         tempDir <- getTemporaryDirectory
         uuid <- show <$> nextRandom
         let root = tempDir </> ("setdown-bench-" ++ uuid)
         createDirectoryIfMissing True root
         pure root
