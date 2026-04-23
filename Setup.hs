import Distribution.Types.BuildInfo
import Distribution.Types.LocalBuildInfo
import Distribution.Types.ComponentLocalBuildInfo
import Distribution.Simple.PreProcess
import Distribution.Simple.Utils
import Distribution.Simple

granuleSuffix :: Suffix
granuleSuffix = Suffix "gr"

granuleSuffixHandler :: PPSuffixHandler
granuleSuffixHandler = (granuleSuffix, preprocessGranuleToHaskell)

-- Do I need to case split on the inputs here?
preprocessGranuleToHaskell :: BuildInfo -> LocalBuildInfo -> ComponentLocalBuildInfo -> PreProcessor
preprocessGranuleToHaskell buildInfo localBuildInfo compLocalBuildInfo = granuleToHaskellHandler

granuleToHaskellHandler :: PreProcessor
granuleToHaskellHandler = 
    PreProcessor {
        platformIndependent = True,
        ppOrdering = \_ _ -> return,
        runPreProcessor = mkSimplePreProcessor $ \inFile outFile verbosity ->
          do info verbosity (inFile++" has been preprocessed to "++outFile)
             -- Make sure grc is in the path.
             -- Run grc on inFile to produce outFile.
             _            
             return ()
    }

main = defaultMainWithHooks simpleUserHooks
