module Hald.Cas
  ( ingestTree,
    deployTreeFromFile,
    collectGarbage,
    restoreStoreFlags,
    enableFsVerityOnCas,
    getDeploymentDigest,
  )
where

import Hald.Cas.Gc
  ( collectGarbage,
    enableFsVerityOnCas,
    restoreStoreFlags,
  )
import Hald.Cas.Ingest
  ( deployTreeFromFile,
    ingestTree,
  )
import Hald.Cas.Verify (getDeploymentDigest)
