module Main (main) where

import Test.Tasty (defaultMain, testGroup)
import BlsEdge (blsEdgeTests)
import Cells (cellTests)
import Conformance (conformanceTests)
import Edge (edgeTests)
import Msm (msmTests)
import Vectors (vectorTests)

main :: IO ()
main = do
  conformance <- conformanceTests
  edge <- edgeTests
  vectors <- vectorTests
  defaultMain (testGroup "cardano-uplc-crypto" [conformance, cellTests, edge, vectors, blsEdgeTests, msmTests])
