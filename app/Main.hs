module Main where

import Domain
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Model
import System.IO (hSetEncoding, stderr, stdout)

-- | Equipas de demonstração da Fase 1
equipasDemo :: [Equipa]
equipasDemo =
  [ Equipa 1 "SL Benfica"     "Lisboa"    PrimeiraLiga
  , Equipa 2 "FC Porto"       "Porto"     PrimeiraLiga
  , Equipa 3 "Sporting CP"    "Lisboa"    PrimeiraLiga
  , Equipa 4 "SC Braga"       "Braga"     PrimeiraLiga
  , Equipa 5 "Vitoria SC"     "Guimaraes" PrimeiraLiga
  , Equipa 6 "Gil Vicente FC" "Barcelos"  PrimeiraLiga
  ]

-- | Jogos disputados nas primeiras 3 jornadas
jogosDemo :: [Jogo]
jogosDemo =
  [ Jogo 101 1 1 2 2 1
  , Jogo 102 1 3 4 3 1
  , Jogo 103 1 5 6 1 1
  , Jogo 104 2 2 5 3 0
  , Jogo 105 2 4 1 1 2
  , Jogo 106 2 6 3 0 2
  , Jogo 107 3 1 3 2 2
  , Jogo 108 3 4 6 2 0
  , Jogo 109 3 5 2 1 2
  ]

configureEncoding :: IO ()
configureEncoding = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8

-- | Obtém o nome de uma equipa pelo seu Id usando a pesquisa recursiva
obterNomeEquipa :: Id -> [Equipa] -> String
obterNomeEquipa eqId equipas =
  case procurarEquipaRec eqId equipas of
    Just eq -> nomeEquipa eq
    Nothing -> "Desconhecida (" ++ show eqId ++ ")"

-- | Formata recursivamente as linhas da tabela classificativa com a posição
formatarLinhasTabelaRec :: Int -> [Equipa] -> [LinhaTabela] -> [String]
formatarLinhasTabelaRec _ _ [] = []
formatarLinhasTabelaRec pos equipas (l:ls) =
  let nome = obterNomeEquipa (equipaRef l) equipas
      linhaTexto =
        show pos ++ "º | "
        ++ nome
        ++ " | J:" ++ show (jogosDisputados l)
        ++ " V:" ++ show (vitorias l)
        ++ " E:" ++ show (empates l)
        ++ " D:" ++ show (derrotas l)
        ++ " GM:" ++ show (golosMarcados l)
        ++ " GS:" ++ show (golosSofridos l)
        ++ " DG:" ++ show (diferencaGolos l)
        ++ " | Pts: " ++ show (totalPontos l)
  in linhaTexto : formatarLinhasTabelaRec (pos + 1) equipas ls

main :: IO ()
main = do
  configureEncoding
  putStrLn "======================================================================"
  putStrLn "   SISTEMA DE GESTAO DE LIGA DESPORTIVA E TORNEIOS - FASE 1 (DEMO)    "
  putStrLn "======================================================================"
  putStrLn ("Equipas inscritas: " ++ show (length equipasDemo))
  putStrLn ("Jogos realizados:  " ++ show (length jogosDemo))
  putStrLn ("Total de golos no campeonato: " ++ show (totalGolosLigaRec jogosDemo))
  putStrLn "----------------------------------------------------------------------"
  putStrLn "TABELA CLASSIFICATIVA ORDENADA (Calculada e Ordenada Recursivamente):"
  putStrLn "----------------------------------------------------------------------"
  let tabelaFinal = calcularTabelaFinal equipasDemo jogosDemo
  let linhasFormatadas = formatarLinhasTabelaRec 1 equipasDemo tabelaFinal
  mapM_ putStrLn linhasFormatadas
  putStrLn "======================================================================"
