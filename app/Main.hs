import Brillo
import Brillo.Interface.Pure.Game
import Data.String (fromString)
import GHC.Float (int2Float)
import GHC.Float.RealFracMethods (float2Int)
import Data.Map as M ( Map, fromList, lookup, update, (!))
import Brillo.Interface.IO.Game (playIO)
import System.Random


type NanpreTable = M.Map (Int, Int) Int

data World = World { table :: NanpreTable, cursor_x :: Int, cursor_y :: Int }

globalScale :: Float
globalScale = 0.5

main :: IO ()
main = do
  w <- initWorld =<< randomRIO (0, length sampleDatas - 1)
  playIO (InWindow (fromString "nanpure simu") (750, 500) (120,100)) white 30
    w
    renderWorld     
    eventHandler
    tickHandler     
            

initWorld :: Int -> IO World
initWorld r = do
  pure $ World { table = fst (sampleDatas ! r) , cursor_x = 0, cursor_y = 0 }
-- initWorld = World { table = sampleData , cursor_x = 0, cursor_y = 0 }

renderWorld :: World -> IO Picture
renderWorld World { table = t,  cursor_x = cx, cursor_y = cy } = do
    pure $
      Scale globalScale globalScale $ Translate (-250) 0 $ Pictures $
          [Color black $ rectangleSolid 900 900] ++
          -- [ Translate (i * 100 - 400) (j * 100 - 400) Color black $ rectangleWire 100 100 | i <- [0..8], j <- [0..8] ] ++
          [ Translate (i * 100 - 400) (j * 100 - 400) $ Color white $ rectangleSolid 95 95 | i <- [0..8], j <- [0..8] ] ++ 
          [ Translate 0 (i * 300 - 450) $ Color red $ rectangleSolid 900 6 | i <- [0..3]] ++ 
          [ Translate (i * 300 - 450) 0 $ Rotate 90 $ Color red $ rectangleSolid 900 6 | i <- [0..3]] ++ 
          [ Translate (int2Float cx * 100 - 400) (int2Float cy * 100 - 400) $ Color blue $ rectangleSolid 88 88] ++
          [ Translate (int2Float cx * 100 - 400) (int2Float cy * 100 - 400) $ Color white $ rectangleSolid 83 83] ++
          [ Translate (int2Float i * 100 - 425) (int2Float j * 100 - 425) $ renderDigit eij | i <- [0..8], j <- [0..8],  Just eij <- [M.lookup (i,j) t]] ++
          [ Translate 500 0 $ Scale 0.5 0.5 $ Text $ fromString $ show $ checkTable t] ++
          [ Translate (500 + 200) (-400) $ Color black $ rectangleWire 400 90] ++
          [ Translate 500 (-425) $ Scale 0.5 0.5 $ Text $ fromString "Random"] ++
          [ Translate (500 + 200) (-300) $ Color black $ rectangleWire 400 90] ++
          [ Translate 500 (-325) $ Scale 0.5 0.5 $ Text $ fromString "Clear"] ++
          -- [ Translate (500 + 100) (-400) $ Color black $ rectangleWire 200 90] ++
          -- [ Translate (500 + 100) (-400) $ Color black $ rectangleWire 200 90] ++
          []

renderDigit :: Int -> Picture
renderDigit n = Scale 0.5 0.5 $ Text $ fromString $ checkDigit n


checkDigit :: Int -> String
checkDigit 0 = " "
checkDigit n | 1 <= n && n <= 9 = show n
checkDigit _ = "\\"


eventHandler :: Event -> World -> IO World
eventHandler (EventKey (MouseButton LeftButton) Down _ (mx, my)) w 
  | - (700 * globalScale) <= mx && mx < 200 * globalScale &&
    - (450 * globalScale) <= my && my < (450 * globalScale) = do 
      let mx' = float2Int $ (mx + 700 * globalScale) / (100 * globalScale)
          my' = float2Int $ (my + 450 * globalScale) / (100 * globalScale)
      pure $ w {cursor_x = mx', cursor_y = my'}
  | 250 * globalScale <= mx && mx < 650 * globalScale &&
    - (450 * globalScale) <= my && my < - (350 * globalScale) = do -- Random
      initWorld =<< randomRIO (0, length sampleDatas - 1)
  | 250 * globalScale <= mx && mx < 650 * globalScale &&
    - (350 * globalScale) <= my && my < - (250 * globalScale) = do --Clear
      pure $ w { table = emptyData}
  | otherwise = pure w
eventHandler (EventKey (Char c) Down _ _) w@World { table = t, cursor_x = cx, cursor_y = cy } 
  | c == 'd' = pure $ w { cursor_x = min 8 $ cx + 1 }
  | c == 'a' = pure $ w { cursor_x = max 0 $ cx - 1 } 
  | c == 'w' = pure $ w { cursor_y = min 8 $ cy + 1 }
  | c == 's' = pure $ w { cursor_y = max 0 $ cy - 1 } 
  | c == '0' = pure $ w { table = M.update (\_ -> Just 0) (cx,cy) t } 
  | c == '1' = pure $ w { table = M.update (\_ -> Just 1) (cx,cy) t } 
  | c == '2' = pure $ w { table = M.update (\_ -> Just 2) (cx,cy) t } 
  | c == '3' = pure $ w { table = M.update (\_ -> Just 3) (cx,cy) t } 
  | c == '4' = pure $ w { table = M.update (\_ -> Just 4) (cx,cy) t } 
  | c == '5' = pure $ w { table = M.update (\_ -> Just 5) (cx,cy) t } 
  | c == '6' = pure $ w { table = M.update (\_ -> Just 6) (cx,cy) t } 
  | c == '7' = pure $ w { table = M.update (\_ -> Just 7) (cx,cy) t } 
  | c == '8' = pure $ w { table = M.update (\_ -> Just 8) (cx,cy) t } 
  | c == '9' = pure $ w { table = M.update (\_ -> Just 9) (cx,cy) t } 
eventHandler (EventKey (SpecialKey c) Down _ _) w@World { table = t, cursor_x = cx, cursor_y = cy } 
  | c == KeyPad0 || c == KeyBackspace = pure $ w { table = M.update (\_ -> Just 0) (cx,cy) t } 
  | c == KeyPad1 = pure $ w { table = M.update (\_ -> Just 1) (cx,cy) t } 
  | c == KeyPad2 = pure $ w { table = M.update (\_ -> Just 2) (cx,cy) t } 
  | c == KeyPad3 = pure $ w { table = M.update (\_ -> Just 3) (cx,cy) t } 
  | c == KeyPad4 = pure $ w { table = M.update (\_ -> Just 4) (cx,cy) t } 
  | c == KeyPad5 = pure $ w { table = M.update (\_ -> Just 5) (cx,cy) t } 
  | c == KeyPad6 = pure $ w { table = M.update (\_ -> Just 6) (cx,cy) t } 
  | c == KeyPad7 = pure $ w { table = M.update (\_ -> Just 7) (cx,cy) t } 
  | c == KeyPad8 = pure $ w { table = M.update (\_ -> Just 8) (cx,cy) t } 
  | c == KeyPad9 = pure $ w { table = M.update (\_ -> Just 9) (cx,cy) t } 

eventHandler _ w =  pure w


checkTable :: NanpreTable -> Bool
checkTable t = 
  let initcount = M.fromList [(i, 0) | i <- [1..9]] :: M.Map Int Int
      rs = 
        all (\i -> 
          all (== 1) $
          foldr (\j b ->
            case M.lookup (i,j) t of
              Just e -> M.update (\n -> Just (n + 1)) e b
              Nothing -> b)
          initcount 
          [0..8]
        ) [0..8]
      ps = 
        all (\j -> 
          all (== 1) $
          foldr (\i b ->
            case M.lookup (i,j) t of
              Just e -> M.update (\n -> Just (n + 1)) e b
              Nothing -> b)
          initcount 
          [0..8]
        ) [0..8]
      gs = 
        all (\i -> 
          all (== 1) $
          foldr (\j b ->
            case M.lookup (i `mod` 3 * 3 + j `mod` 3 , i `div` 3 * 3 + j `div` 3) t of
              Just e -> M.update (\n -> Just (n + 1)) e b
              Nothing -> b)
          initcount 
          [0..8]
        ) [0..8]
    in 
      rs && ps && gs
      


tickHandler :: Float -> World -> IO World
tickHandler _  = pure



emptyData :: NanpreTable
emptyData = M.fromList [((i,j), 0) | i <- [0..8], j <- [0..8]]

sampleData :: NanpreTable
sampleData = 
  M.fromList $
    [ ((i,j), (j `mod` 3 * 3 + j `div` 3 + i) `mod` 9 + 1)
    | i <- [0..8], j <- [0..8]
    ]

-- id,  問題部、回答例

sampleDatas :: M.Map Int (NanpreTable, Maybe NanpreTable)
sampleDatas = M.fromList
  [ (0, (M.fromList [((i,j), 0) | i <- [0..8], j <- [0..8]], Nothing))
  , (1, (sampleData, Just sampleData))
  
  ]