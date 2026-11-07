{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE MonoLocalBinds #-}

module Engine.NEAT.Genetics.Critters where

import Control.Monad (replicateM)
import Engine.NEAT.NeatMonad
    ( getConfig
    , nextRandom
    , nxi
    , liftIO
    , Config(num_outputs, num_inputs)
    , NeatM
    , Random(..)) 
import RealNum
import Engine.NEAT.Genetics.Genes
    ( mkRegular
    , NType
    , Connection(..)
    , Node(..)
    , Role(..)
    , NLoc(..))

-- |Critter comprises the nodes, which are really the neurons,
--  and the indices inputs, outputs, and hidden, which defines
--  the functionality of the nodes (neurons)
--  We also have connections, which are the connections
--  among the nodes.
data Critter a = Critter { nodes        :: [Node a]
                       , inputs         :: [Int] -- ^ indices of the input nodes
                       , outputs        :: [Int] -- ^ indices of the output nodes
                       , hidden         :: [Int] -- ^ indices of the hidden nodes
                       , connections    :: [Connection a]
                       , number_inputs  :: Int
                       , number_outputs :: Int
                       } deriving Show

class Eval a where
  ecrit :: [a] -> NeatM a [a]
  epop  :: [a] -> NeatM a [[a]]

node :: NType a -> Role -> NLoc a -> Node a
node nt r l = Node { ntype = nt, role = r, loc = l }

rloc :: (RealNum a, Random a) => NeatM a (NLoc a)
rloc = NLoc <$> rc <*> rc <*> rc
  where rc = nextRandom (-1.0, 1.0)

rwei :: (RealNum a, Random a) => NeatM a a
rwei = nextRandom (0.0, 5.0)

conn :: (RealNum a, Random a) => Int -> Int -> NeatM a Int -> NeatM a (Connection a)
conn in' out' innov = do
  innov' <- innov
  rwei'  <- rwei
  return $ Connection { innovation = innov'
                      , node_in    = in'
                      , node_out   = out'
                      , weight     = rwei'
                      , enabled    = True
                      }

mkCritter :: [Node a] -> [NeatM a (Connection a)] -> NeatM a (Critter a)
mkCritter ns cs = do
  cfg <- getConfig
  cs' <- mapM id cs
  let crit = Critter { nodes          = ns
                     , connections    = cs'
                     , number_inputs  = cfg.num_inputs
                     , number_outputs = cfg.num_outputs
                     , inputs         = findInputs
                     , outputs        = findOutputs
                     , hidden         = findHidden
                     }
  return crit
    where
      findInputs :: [Int]
      findInputs = [i | (n, i) <- zip ns [0..], n.role == Input] 
      
      findOutputs :: [Int]
      findOutputs = [i | (n, i) <- zip ns [0..], n.role == Output]

      findHidden :: [Int]
      findHidden = [i | (n, i) <- zip ns [0..], n.role == Hidden]

genCritter :: forall a. (RealNum a, Random a) => NeatM a (Critter a)
genCritter = do
  cfg <- getConfig
  let conns = genconn cfg.num_inputs cfg.num_outputs
  liftIO $ print cfg.num_inputs
  liftIO $ print cfg.num_outputs
  liftIO $ print (length conns)
  ins  <- nodes cfg.num_inputs  Input
  outs <- nodes cfg.num_outputs Output
  mkCritter (ins ++ outs) conns
  where
    nodes :: Int -> Role -> NeatM a [Node a]
    nodes cnt r = replicateM cnt (node mkRegular r <$> rloc)

    genconn :: Int -> Int -> [NeatM a (Connection a)]
    genconn ins outs = [conn i j nxi | i <- [0..(ins-1)], j <- [ins..(ins+outs-1)]]
