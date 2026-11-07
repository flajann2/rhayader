module Main where

import Engine.NEAT

default (Double)
main :: IO ()
main = do
  let iconfig = initialConfig
  evalStateT (runNM mainNM) iconfig

mainNM :: NeatM ()
mainNM = do 
  critter <- genCritter
  liftIO $ pPrint critter
