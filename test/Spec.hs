module Main (main) where

import Test.HUnit
import Tarefa1Spec
import Tarefa2Spec
import Tarefa3Spec

-- | Main test suite grouping all tasks
testSuite :: Test
testSuite = TestLabel "Tower Defense Test Suite" $ test [
    testsTarefa1,
    testsTarefa2,
    testsTarefa3
  ]
  where
    testsTarefa1 = TestLabel "Tarefa 1 - Validação do Jogo" testesTarefa1
    testsTarefa2 = TestLabel "Tarefa 2 - Funções Auxiliares" testesTarefa2
    testsTarefa3 = TestLabel "Tarefa 3 - Mecânica do Jogo" testesTarefa3

main :: IO ()
main = runTestTTAndExit testSuite
