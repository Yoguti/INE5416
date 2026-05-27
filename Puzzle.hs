module Puzzle where

-- ===========================================
-- Gustavo Rodrigues Alves D'Angelo - 23102761
-- Klaus Schneider - 23203332
-- ===========================================

import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Bits

data Puzzle = Puzzle
  { grid     :: Vector (Vector Int)
  , mask     :: Vector (Vector Int)
  , top      :: Vector Int -- número de prédios visíveis do topo para cada coluna
  , bottom   :: Vector Int -- "" do fundo para cada coluna
  , left     :: Vector Int -- "" da esquerda para cada linha
  , right    :: Vector Int -- "" da direita para cada linha
  , rowUsed  :: Vector Int
  , colUsed  :: Vector Int
  , size :: Int
  }

-- INTERFACE functions

-- Insere um valor e atualiza restrições
placeValue :: Int -> Int -> Int -> Puzzle -> Puzzle
placeValue x y val puzzle =
  let newEl = setElement x y puzzle val
      newRow = setRowUsed y val newEl
      newCol = setColUsed x val newRow
      finalPuzzle = updateMask x y val newCol
  in finalPuzzle

-- Verifica se uma altura h pode ser colocada
isPossible :: Int -> Int -> Int -> Puzzle -> Bool
isPossible x y h puzzle =
  let m = mask puzzle
      val = (m V.! y) V.! x
     -- usa bitmasks para representar quais números ainda são possíveis em cada célula.
      -- O valor em mask[y][x] é um inteiro 2^n - 1, onde n é o tamanho do puzzle. ex: 8x8 -> 255 (11111111)
      maskOk = testBit val (h - 1) -- vê se o bit h-1 (0-indexing) está setado 
      rowOk  = not (rowHas y h puzzle)
      colOk  = not (colHas x h puzzle)
  in maskOk && rowOk && colOk

-- Printa o estado atual do puzzle
displayPuzzle :: Puzzle -> IO ()
displayPuzzle p = putStr (showPuzzle p)

-- bitmask functions

-- Remove uma opção da bitmask de uma celula
removeOption :: Int -> Int -> Int -> Puzzle -> Puzzle
removeOption x y h puzzle =
  let m = mask puzzle
      row = m V.! y
      currentVal = row V.! x
      newVal = clearBit currentVal (h - 1)
      newRow = row V.// [(x, newVal)]
      newMask = m V.// [(y, newRow)]
  in puzzle { mask = newMask }

-- Retorna a menor opção disponível
getOptionValue :: Int -> Int -> Puzzle -> Int
getOptionValue x y puzzle =
  let m = mask puzzle
      val = (m V.! y) V.! x
-- conta quantos zeros tem no final do número, o resultado + 1 é o número da opção mais baixa disponível (ex: 00101000 -> a mais baixa é a 4)      
  in countTrailingZeros val + 1


-- Bitmask functions pra RowUsed e ColUsed

-- Verifica uso de valor na linha
rowHas :: Int -> Int -> Puzzle -> Bool
rowHas y val puzzle =
  testBit (rowUsed puzzle V.! y) (val - 1)

-- Verifica uso de valor na coluna
colHas :: Int -> Int -> Puzzle -> Bool
colHas x val puzzle =
  testBit (colUsed puzzle V.! x) (val - 1)

-- Seta bit de uso na linha
setRowUsed :: Int -> Int -> Puzzle -> Puzzle
setRowUsed y val puzzle =
  let row = rowUsed puzzle V.! y
      newRow = setBit row (val - 1)
      newVec = rowUsed puzzle V.// [(y, newRow)]
  in puzzle { rowUsed = newVec }

-- Seta bit de uso na coluna
setColUsed :: Int -> Int -> Puzzle -> Puzzle
setColUsed x val puzzle =
  let col = colUsed puzzle V.! x
      newCol = setBit col (val - 1)
      newVec = colUsed puzzle V.// [(x, newCol)]
  in puzzle { colUsed = newVec }

-- Limpa bit de uso na linha
clearRowUsed :: Int -> Int -> Puzzle -> Puzzle
clearRowUsed y val puzzle =
  let row = rowUsed puzzle V.! y
      newRow = clearBit row (val - 1)
      newVec = rowUsed puzzle V.// [(y, newRow)]
  in puzzle { rowUsed = newVec }

-- Limpa bit de uso na coluna
clearColUsed :: Int -> Int -> Puzzle -> Puzzle
clearColUsed x val puzzle =
  let col = colUsed puzzle V.! x
      newCol = clearBit col (val - 1)
      newVec = colUsed puzzle V.// [(x, newCol)]
  in puzzle { colUsed = newVec }

-- operation functions

-- Atualiza opções em células da mesma coluna
updateCol :: Int -> Int -> Int -> Int -> Vector Int -> Vector Int
updateCol currentY targetY targetX val row =
  V.imap (\i cell ->
    if i == targetX && currentY /= targetY
    then clearBit cell (val - 1)
    else cell
  ) row -- atualiza a coluna, removendo a opção val das outras células da mesma coluna

-- Atualiza opções em células da mesma linha
updateRow :: Int -> Int -> Vector Int -> Vector Int
updateRow x val row =
  V.imap (\i cell ->
    if i == x
    then cell
    else clearBit cell (val - 1)
  ) row -- atualiza a linha, removendo a opção val das outras células da mesma linha

-- atualiza a row/col da mask depois de colocar um valor
updateMask :: Int -> Int -> Int -> Puzzle -> Puzzle
updateMask x y val puzzle =
  let m = mask puzzle
      newMask = V.imap (\i r -> 
        if i == y 
          then updateRow x val r
          else updateCol i y x val r
        ) m
  in puzzle { mask = newMask }

-- utility functions

drawBorder :: Int -> String
drawBorder n = "    " ++ replicate (n * 2 + 1) '-'

showCol :: Vector Int -> String
showCol gridCol = 
  "    " ++ unwords (map formatNum (V.toList gridCol))

showRow :: Int -> Vector Int -> Int -> String
showRow left gridRow right = 
  formatNum left ++ " | " ++ unwords (map formatNum (V.toList gridRow)) ++ " | " ++ formatNum right

-- Monta tudo para visualização
showPuzzle :: Puzzle -> String
showPuzzle p = unlines (
  [showCol (top p), drawBorder (size p)]
  ++
  zipWith3 showRow (V.toList (left p)) (V.toList (grid p)) (V.toList (right p))
  ++ 
  [drawBorder (size p), showCol (bottom p)] 
  )

formatNum :: Int -> String
formatNum n = if n == 0 then " " else show n

getElement :: Int -> Int -> Puzzle -> Int
getElement x y puzzle =
   (grid puzzle V.! y) V.! x

setElement :: Int -> Int -> Puzzle -> Int -> Puzzle
setElement x y puzzle val =
  let yRow = grid puzzle V.! y
      newRow = yRow V.// [(x, val)]
      newGrid = grid puzzle V.// [(y, newRow)]
  in puzzle { grid = newGrid }

isEmpty :: Int -> Int -> Puzzle -> Bool
isEmpty x y puzzle = getElement x y puzzle == 0