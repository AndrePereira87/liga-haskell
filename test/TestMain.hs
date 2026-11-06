module Main where

import Model
import Domain

-- | Conjunto inicial de equipas de teste (6 clubes da Primeira Liga)
equipasTeste :: [Equipa]
equipasTeste =
  [ Equipa 1 "SL Benfica"     "Lisboa"    PrimeiraLiga
  , Equipa 2 "FC Porto"       "Porto"     PrimeiraLiga
  , Equipa 3 "Sporting CP"    "Lisboa"    PrimeiraLiga
  , Equipa 4 "SC Braga"       "Braga"     PrimeiraLiga
  , Equipa 5 "Vitoria SC"     "Guimaraes" PrimeiraLiga
  , Equipa 6 "Gil Vicente FC" "Barcelos"  PrimeiraLiga
  ]

-- | Conjunto inicial de jogos de teste (9 partidas distribuídas por 3 jornadas)
jogosTeste :: [Jogo]
jogosTeste =
  [ -- Jornada 1
    Jogo 101 1 1 2 2 1  -- SL Benfica 2 - 1 FC Porto
  , Jogo 102 1 3 4 3 1  -- Sporting CP 3 - 1 SC Braga
  , Jogo 103 1 5 6 1 1  -- Vitoria SC 1 - 1 Gil Vicente FC
    -- Jornada 2
  , Jogo 104 2 2 5 3 0  -- FC Porto 3 - 0 Vitoria SC
  , Jogo 105 2 4 1 1 2  -- SC Braga 1 - 2 SL Benfica
  , Jogo 106 2 6 3 0 2  -- Gil Vicente FC 0 - 2 Sporting CP
    -- Jornada 3
  , Jogo 107 3 1 3 2 2  -- SL Benfica 2 - 2 Sporting CP
  , Jogo 108 3 4 6 2 0  -- SC Braga 2 - 0 Gil Vicente FC
  , Jogo 109 3 5 2 1 2  -- Vitoria SC 1 - 2 FC Porto
  ]

main :: IO ()
main = do
  putStrLn "=== Dados de Teste Carregados (Fase 1) ==="
  putStrLn ("Equipas registadas: " ++ show (length equipasTeste))
  putStrLn ("Jogos registados:   " ++ show (length jogosTeste))
  putStrLn ("Total de golos:     " ++ show (totalGolosLigaRec jogosTeste))
