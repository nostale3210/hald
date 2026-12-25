module Hald.Cas
  ( ingestTree,
    deployTreeFromFile,
    deployTreeFromFileKeepMutable,
    collectGarbage,
    restoreStoreFlags,
    restoreStoreFlagsFor,
    enableFsVerityOnCas,
    getDeploymentDigest,
  )
where

import Hald.Cas.Gc
  ( collectGarbage,
    enableFsVerityOnCas,
    restoreStoreFlags,
    restoreStoreFlagsFor,
  )
import Hald.Cas.Ingest
  ( deployTreeFromFile,
    deployTreeFromFileKeepMutable,
    ingestTree,
  )
import Hald.Cas.Verify (getDeploymentDigest)
