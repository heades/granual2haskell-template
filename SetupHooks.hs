{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE StaticPointers #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
module SetupHooks (setupHooks) where

import Distribution.Simple.SetupHooks
import Distribution.Utils.Path (FileOrDir(..),makeSymbolicPath, moduleNameSymbolicPath, (<.>), (</>), makeRelativePathEx, SymbolicPathX,AllowAbsolute(..), Source, replaceExtensionSymbolicPath, RelativePath)
import Distribution.ModuleName (fromString)
import Control.Monad.IO.Class (MonadIO(..))
import Distribution.Simple.Glob (matchDirFileGlob)
import Distribution.CabalSpecVersion (CabalSpecVersion(CabalSpecV3_14))
import Distribution.Verbosity (normal)
import Distribution.Utils.ShortText (toShortText)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Distribution.Compat.Prelude (nonEmpty)

setupHooks :: SetupHooks
setupHooks = noSetupHooks { buildHooks = BuildHooks (Just grBuildRules) Nothing }

-- BuildHooks:      `preBuildComponentRules`
-- Inputs:          `PreBuildComponentRules`
-- Rules:           `rules`
-- Rule:            `staticRule`
-- Command:         `mkCommand`
-- Monitor changes: `addRuleMonitors`

grBuildRules :: PreBuildComponentRules
grBuildRules = rules (static ()) $ \env -> do 
    -- Compute relative paths to granule source files.    
    _grFiles <- liftIO glob
    case _grFiles of
        Nothing -> return ()
        Just grFiles -> -- Only preprocess when we have some files to process. 
            do registerRule_ (toShortText "rule_gr2hs") $ gr2hsRule grFiles 
    where
        glob :: IO (Maybe (NonEmpty (SymbolicPathX 'OnlyRelative Source File)))
        glob = matchDirFileGlob 
                            normal 
                            CabalSpecV3_14 
                            (Just $ makeSymbolicPath "src/Granule/") 
                            (makeRelativePathEx "*.gr") >>= (return . nonEmpty)

gr2hsRule :: NonEmpty (SymbolicPathX 'OnlyRelative Source File) -> Rule
gr2hsRule grFiles = staticRule (grCmd grFiles) (grFileDepends grFiles) (hsFiles grFiles)
    where        
        grCmd = mkCommand (static Dict) $ static gr
                
        gr arg = do { return () }
        
        grFileDepends = NE.toList . NE.map (FileDependency . grDir)

grDir :: RelativePath Source File -> Location
grDir = Location (makeSymbolicPath "Granule")

hsFiles :: NonEmpty (SymbolicPathX 'OnlyRelative Source File)
        -> NonEmpty Location
hsFiles grFiles = NE.map (grDir . grFile2hsFile) grFiles

grFile2hsFile :: SymbolicPathX 'OnlyRelative Source File
              -> SymbolicPathX 'OnlyRelative Source File
grFile2hsFile = flip replaceExtensionSymbolicPath ".hs"
