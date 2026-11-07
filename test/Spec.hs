{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GHC2021, OverloadedRecordDot #-}

module Main where

import Engine.NEAT
    ( Critter(number_outputs, nodes, connections, number_inputs)
    , Role(Output, Input, Hidden)
    , NLoc(..)
    , NeatM(runNM)
    , Config(population_size)
    , liftIO
    , getConfig
    , nxi
    , mkRegular
    , node
    , conn
    , mkCritter
    , genCritter
    , mkInhiborty
    , mkPurkinje
    , mkPyramidal
    , initialConfig
    , evalStateT
    , pPrint )

import Test.Hspec

main :: IO ()
main = evalStateT (runNM mainNM) initialConfig

-- | Deterministic test placement: node i sits at (i, 0, 0).
at :: Double -> NLoc Double
at i = NLoc i 0 0

mainNM :: NeatM Double ()
mainNM = do
  cfg     <- getConfig
  critter <- mkCritter [ node mkRegular              Input  (at 0)
                       , node mkRegular             Input  (at 1)
                       , node mkRegular             Input  (at 2)
                       , node (mkPyramidal 0.5)     Hidden (at 3)
                       , node (mkPurkinje  0.5 0.1) Hidden (at 4)
                       , node mkInhiborty           Hidden (at 5)
                       , node mkRegular             Output (at 6)
                       , node mkRegular             Output (at 7)
                       ] [ conn 0 3 nxi
                         , conn 1 3 nxi
                         , conn 2 3 nxi
                         , conn 0 4 nxi
                         , conn 1 4 nxi
                         , conn 2 4 nxi
                         , conn 3 6 nxi
                         , conn 4 6 nxi
                         , conn 3 7 nxi
                         , conn 4 7 nxi
                         ]
  critgen <- genCritter
  liftIO $ do
    putStrLn "****** configuration ******"
    pPrint cfg
    putStrLn "****** manual critter ******"
    pPrint critter
    putStrLn "****** generated critter ******"
    pPrint critgen
    hspec $ do
      describe "Critter" $ do
        it "has 8 nodes" $
          length critter.nodes `shouldBe` 8

      describe "GenCritter" $ do
        it "has connections" $
          length critgen.connections
            `shouldBe` critgen.number_inputs * critgen.number_outputs

      describe "Config" $ do
        it "has the initial population size set to 100" $
          cfg.population_size `shouldBe` (100 :: Int)
