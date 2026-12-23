package freechips.rocketchip.system

case class RocketXsaiParams(
  maxTileM:       Int     = 128,
  maxTileN:       Int     = 128,
  maxTileK:       Int     = 64,
  tlenb:          Int     = 8192,
  trlenb:         Int     = 64,
  alenb:          Int     = 65536,
  numSyncRegs:    Int     = 16,
  preCommitDepth:  Int     = 16,
  uTlbEntries:    Int     = 16,
  enableDifftest: Boolean = true,
) {
  require(numSyncRegs > 0 && numSyncRegs <= 32)
}
