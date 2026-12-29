{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

module CounterTest where

import Control.Concurrent.Async (replicateConcurrently)
import Control.Monad (replicateM, replicateM_)
import Data.List (sort)
import Test.HUnit
import TestRunner

import Thrift.Monad (newCounter)

main :: IO ()
main = testRunner $ TestList
  [ TestLabel "unused sequence numbers" $ TestCase $ do
      next <- newCounter
      -- Successful requests ignore the fallback sequence number. Forcing
      -- the next one must fit on the test's 1 MiB stack regardless of traffic.
      replicateM_ 200000 next
      assertEqual "next sequence number" 200000 =<< next
  , TestLabel "shared counter" $ TestCase $ do
      next <- newCounter
      batches <- replicateConcurrently 4 (replicateM 1000 next)
      assertBool "no gaps or duplicates" (sort (concat batches) == [0..3999])
  ]
