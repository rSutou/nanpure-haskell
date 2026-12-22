module Solver () 
where

import Data.Map as M
import Structures

data SolveContext = 
    SolveContext 
    { residualTable :: M.Map (Int, Int) [Int]
    -- , rowResiduals :: M.Map Int (M.Map Int [Int])
    -- , columnResiduals :: M.Map Int (M.Map Int [Int])
    -- , blockResiduals :: M.Map Int (M.Map Int [Int])
    }
    
    
initSolveContext :: NanpreTable -> SolveContext
initSolveContext t =
    let sc = SolveContext 
            { residualTable = M.fromList [((i,j),[1..9]) | i <- [0..8], j <- [0..8]]
            } 
    in
    M.foldrWithKey
    (\(i,j) n sc -> sc)
    sc t
    
