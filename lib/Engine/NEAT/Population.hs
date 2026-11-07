module Engine.NEAT.Population where

import Engine.NEAT.Genetics.Critters
import Engine.NEAT.NeatMonad ( NeatM )

data Population a = Population { critters :: [Critter a]
                               , epsilon :: [Maybe Float]
                               } deriving Show

genPopulation :: NeatM a (Population a)
genPopulation = undefined
