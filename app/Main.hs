module Main where

import Domain
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Model
import System.IO (hSetEncoding, stderr, stdout)

-- | Equipas de demonstração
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

-- | [FASE 2 - MUDADO: usa procurarEquipa em vez de procurarEquipaRec]
-- Obtém o nome de uma equipa pelo seu Id usando pesquisa segura (Maybe).
obterNomeEquipa :: Id -> [Equipa] -> String
obterNomeEquipa eqId equipas =
  case procurarEquipa eqId equipas of
    Just eq -> nomeEquipa eq
    Nothing -> "Desconhecida (" ++ show eqId ++ ")"

-- | [FASE 2 - MUDADO: substitui formatarLinhasTabelaRec por função pura para zipWith]
-- Formata uma única linha da tabela classificativa dada a sua posição.
formatarLinha :: [Equipa] -> Int -> LinhaTabela -> String
formatarLinha equipas pos l =
  let nome = obterNomeEquipa (equipaRef l) equipas
  in show pos ++ "º | "
     ++ nome
     ++ " | J:" ++ show (jogosDisputados l)
     ++ " V:" ++ show (vitorias l)
     ++ " E:" ++ show (empates l)
     ++ " D:" ++ show (derrotas l)
     ++ " GM:" ++ show (golosMarcados l)
     ++ " GS:" ++ show (golosSofridos l)
     ++ " DG:" ++ show (diferencaGolos l)
     ++ " | Pts: " ++ show (totalPontos l)

-- | [FASE 2 - ADICIONADO]
-- Formata uma estatística Maybe para exibição segura no terminal.
mostrarMedia :: Maybe Double -> String
mostrarMedia Nothing  = "N/A (sem jogos)"
mostrarMedia (Just m) = show m

main :: IO ()
main = do
  configureEncoding
  putStrLn "======================================================================"
  putStrLn "   SISTEMA DE GESTAO DE LIGA DESPORTIVA E TORNEIOS - FASE 2 (DEMO)    "
  putStrLn "======================================================================"
  putStrLn ("Equipas inscritas: " ++ show (length equipasDemo))
  putStrLn ("Jogos realizados:  " ++ show (length jogosDemo))
  putStrLn ("Total de golos no campeonato: " ++ show (totalGolosLiga jogosDemo))
  putStrLn ("Media de golos por jogo:      " ++ mostrarMedia (mediaGolosLiga jogosDemo))
  putStrLn ("Media de golos (Jornada 1):   " ++ mostrarMedia (mediaGolosJornada 1 jogosDemo))
  putStrLn ("Jogos com goleada (>= 4 g.):  " ++ show (length (jogosComGoleada jogosDemo)))
  putStrLn "----------------------------------------------------------------------"
  putStrLn "TABELA CLASSIFICATIVA ORDENADA (Validada com Either + HOFs + Folds):"
  putStrLn "----------------------------------------------------------------------"
  case calcularTabelaSegura equipasDemo jogosDemo of
    Left erro ->
      putStrLn ("Erro de validacao: " ++ show erro)
    Right tabelaFinal -> do
      let linhasFormatadas = zipWith (formatarLinha equipasDemo) [1..] tabelaFinal
      mapM_ putStrLn linhasFormatadas
      putStrLn "----------------------------------------------------------------------"
      putStrLn ("Equipas invictas: " ++ show (nomesEquipasInvictas equipasDemo tabelaFinal))
      case melhorAtaque tabelaFinal of
        Just atk -> putStrLn ("Melhor ataque: " ++ obterNomeEquipa (equipaRef atk) equipasDemo ++ " (" ++ show (golosMarcados atk) ++ " golos)")
        Nothing  -> putStrLn "Melhor ataque: N/A"
      case melhorDefesa tabelaFinal of
        Just def -> putStrLn ("Melhor defesa: " ++ obterNomeEquipa (equipaRef def) equipasDemo ++ " (" ++ show (golosSofridos def) ++ " golos sofridos)")
        Nothing  -> putStrLn "Melhor defesa: N/A"
  putStrLn "----------------------------------------------------------------------"
  putStrLn "EXEMPLOS DE VALIDACAO EXPLICITA (Either ErroDominio):"
  putStrLn ("  Jogo golos negativos -> " ++ show (validarJogo equipasDemo (Jogo 901 1 1 2 (-1) 0)))
  putStrLn ("  Jogo mesma equipa    -> " ++ show (validarJogo equipasDemo (Jogo 902 1 1 1 2 2)))
  putStrLn "======================================================================"
