module Test.Spago.Script where

import Test.Prelude

import Data.Array as Array
import Node.FS.Sync as FS.Sync
import Spago.Command.Script as ScriptCommand
import Spago.FS as FS
import Spago.Path as Path
import Spago.Paths as Paths
import Test.Spec (Spec)
import Test.Spec as Spec
import Test.Spec.Assertions as Assert
import Test.Spec.Assertions (shouldReturn)
import Test.Spec.Assertions.String (shouldContain)

spec :: CommandLocks -> Spec Unit
spec locks = Spec.parallel $ Spec.around (withBuildLock locks) do
  Spec.describe "script" do

    Spec.it "runs a file without a workspace" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "script/hello", dst: testCwd </> "." }
      spago [ "script", "Hello.purs" ] >>= shouldBeSuccessOutput (fixture "script/hello-output.txt")

      scratchDir <- findScratchDir (testCwd </> "Hello.purs")
      case scratchDir of
        Nothing -> Assert.fail "Could not find the script scratch workspace"
        Just dir -> do
          FS.exists (dir </> "spago.yaml") `shouldReturn` false
          FS.exists (dir </> "spago.lock") `shouldReturn` false
          bundles <- FS.ls (dir </> "bundles")
          Array.length bundles `shouldEqual` 1

    Spec.it "adds packages from #from directives" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "script/from", dst: testCwd </> "." }
      spago [ "script", "From.purs" ] >>= shouldBeSuccessOutput (fixture "script/from-output.txt")

    Spec.it "reports packages missing from the package set" \{ spago, fixture, testCwd } -> do
      FS.copyTree { src: fixture "script/from-missing", dst: testCwd </> "." }
      result <- spago [ "script", "Bad.purs" ]
      let stderr = either _.stderr _.stderr result
      isLeft result `shouldEqual` true
      stderr `shouldContain` "Bad.purs"
      stderr `shouldContain` "line 4"
      stderr `shouldContain` "ordered-collectionz"
      stderr `shouldContain` "is not in package set"
      stderr `shouldContain` "Did you mean ordered-collections"

findScratchDir :: LocalPath -> Aff (Maybe GlobalPath)
findScratchDir scriptPath = do
  canonical <- liftEffect $ FS.Sync.realpath $ Path.toRaw $ Path.toGlobal scriptPath
  let base = Paths.globalCachePath </> "script"
  baseExists <- FS.exists base
  if not baseExists then pure Nothing
  else do
    entries <- FS.ls base
    matches <- for entries \name -> do
      let dir = base </> name
      meta <- FS.readJsonFile ScriptCommand.scriptMetaCodec (dir </> "script-meta.json")
      pure case meta of
        Right { entryPoint } | entryPoint == canonical -> Just dir
        _ -> Nothing
    pure $ Array.head $ Array.mapMaybe identity matches
