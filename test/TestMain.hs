module Main where

import Domain
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Model
import System.IO (hSetEncoding, stderr, stdout)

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

configureEncoding :: IO ()
configureEncoding = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
  | expected == actual = putStrLn ("[OK] " ++ label)
  | otherwise = error $ "[FALHOU] " ++ label
      ++ " | esperado=" ++ show expected
      ++ " | obtido=" ++ show actual

testResultadosEPontos :: IO ()
testResultadosEPontos = do
  let j1 = Jogo 101 1 1 2 2 1
  let j2 = Jogo 103 1 5 6 1 1
  assertEqual "resultado vitoria casa" VitoriaCasa (resultadoJogo j1)
  assertEqual "pontos casa na vitoria" 3 (pontosObtidosCasa j1)
  assertEqual "pontos fora na derrota" 0 (pontosObtidosFora j1)
  assertEqual "resultado empate" Empate (resultadoJogo j2)
  assertEqual "total golos jogo" 3 (totalGolosJogo j1)

testPesquisaEFiltragemRec :: IO ()
testPesquisaEFiltragemRec = do
  assertEqual "equipa existente (Id 1)" True (existeEquipaRec 1 equipasTeste)
  assertEqual "equipa inexistente (Id 99)" False (existeEquipaRec 99 equipasTeste)
  assertEqual "jogos disputados pelo Benfica" 3 (length (jogosDaEquipaRec 1 jogosTeste))
  assertEqual "jogos da 1a jornada" 3 (length (jogosDaJornadaRec 1 jogosTeste))
  assertEqual "vitorias do FC Porto" 2 (contarVitoriasRec 2 jogosTeste)

testTabelaEOrdenacaoRec :: IO ()
testTabelaEOrdenacaoRec = do
  assertEqual "total de golos na liga (acumulador)" 26 (totalGolosLigaRec jogosTeste)
  let tabela = calcularTabelaFinal equipasTeste jogosTeste
  assertEqual "equipas invictas (Sporting e Benfica)" 2 (length (equipasInvictasRec tabela))
  case tabela of
    (lider:_) -> do
      assertEqual "lider da tabela (Sporting CP por saldo +4)" 3 (equipaRef lider)
      assertEqual "pontos do lider" 7 (totalPontos lider)
      assertEqual "diferenca de golos do lider" 4 (diferencaGolos lider)
    [] -> error "[FALHOU] tabela vazia inesperada"

main :: IO ()
main = do
  configureEncoding
  putStrLn "=== Testes Unitarios do Sistema de Gestao de Liga Desportiva (Fase 1) ==="
  testResultadosEPontos
  testPesquisaEFiltragemRec
  testTabelaEOrdenacaoRec
  putStrLn "Todos os testes da Fase 1 passaram com sucesso."
