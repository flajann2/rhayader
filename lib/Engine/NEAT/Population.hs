module Engine.NEAT.Population where

import Engine.NEAT.Genetics.Critters
import Engine.NEAT.NeatMonad ( SS )

data Population a = Population { critters :: [Critter a]
                               , epsilon :: [Maybe Float]
                               } deriving Show

genPopulation :: SS a (Population a)
genPopulation = undefined
