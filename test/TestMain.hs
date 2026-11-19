-- Declara o módulo principal executável deste ficheiro de testes (o ponto de entrada é a função `main`).
module Main where

-- Importa todas as funções puras e algoritmos recursivos da lógica de negócio (src/Domain.hs).
import Domain
-- Importa utilitários para configurar a codificação de texto para UTF-8 (necessário no Windows para acentos).
import GHC.IO.Encoding (setLocaleEncoding, utf8)
-- Importa os tipos de dados do modelo: Equipa, Jogo, LinhaTabela, Resultado, Divisao (src/Model.hs).
import Model
-- Importa funções de I/O para definir a codificação dos canais de saída (stdout) e erro (stderr).
import System.IO (hSetEncoding, stderr, stdout)

-- | Conjunto inicial de equipas de teste (6 clubes da Primeira Liga)
-- Lista imutável de `Equipa` usada como massa de dados fixa para todos os testes abaixo.
equipasTeste :: [Equipa]
equipasTeste =
  [ Equipa 1 "SL Benfica"     "Lisboa"    PrimeiraLiga -- Equipa com Id=1, nome, cidade e divisão
  , Equipa 2 "FC Porto"       "Porto"     PrimeiraLiga -- Equipa com Id=2
  , Equipa 3 "Sporting CP"    "Lisboa"    PrimeiraLiga -- Equipa com Id=3
  , Equipa 4 "SC Braga"       "Braga"     PrimeiraLiga -- Equipa com Id=4
  , Equipa 5 "Vitoria SC"     "Guimaraes" PrimeiraLiga -- Equipa com Id=5
  , Equipa 6 "Gil Vicente FC" "Barcelos"  PrimeiraLiga -- Equipa com Id=6
  ]

-- | Conjunto inicial de jogos de teste (9 partidas distribuídas por 3 jornadas)
-- Cada construtor `Jogo` recebe: idJogo, jornada, idCasa, idFora, golosCasa, golosFora.
jogosTeste :: [Jogo]
jogosTeste =
  [ -- Jornada 1
    Jogo 101 1 1 2 2 1  -- Jogo 101, Jornada 1: SL Benfica (1) 2 - 1 FC Porto (2)
  , Jogo 102 1 3 4 3 1  -- Jogo 102, Jornada 1: Sporting CP (3) 3 - 1 SC Braga (4)
  , Jogo 103 1 5 6 1 1  -- Jogo 103, Jornada 1: Vitoria SC (5) 1 - 1 Gil Vicente FC (6)
    -- Jornada 2
  , Jogo 104 2 2 5 3 0  -- Jogo 104, Jornada 2: FC Porto (2) 3 - 0 Vitoria SC (5)
  , Jogo 105 2 4 1 1 2  -- Jogo 105, Jornada 2: SC Braga (4) 1 - 2 SL Benfica (1)
  , Jogo 106 2 6 3 0 2  -- Jogo 106, Jornada 2: Gil Vicente FC (6) 0 - 2 Sporting CP (3)
    -- Jornada 3
  , Jogo 107 3 1 3 2 2  -- Jogo 107, Jornada 3: SL Benfica (1) 2 - 2 Sporting CP (3)
  , Jogo 108 3 4 6 2 0  -- Jogo 108, Jornada 3: SC Braga (4) 2 - 0 Gil Vicente FC (6)
  , Jogo 109 3 5 2 1 2  -- Jogo 109, Jornada 3: Vitoria SC (5) 1 - 2 FC Porto (2)
  ]

-- Configura a codificação da consola para UTF-8 para evitar caracteres estranhos nos prints no Windows.
configureEncoding :: IO ()
configureEncoding = do
  setLocaleEncoding utf8 -- Define UTF-8 como codificação global do programa
  hSetEncoding stdout utf8 -- Garante que `putStrLn` escreve em UTF-8
  hSetEncoding stderr utf8 -- Garante que mensagens de erro saem em UTF-8

-- Função auxiliar de asserção (mini-framework de testes sem dependências externas).
-- Recebe uma descrição (`label`), o valor esperado (`expected`) e o valor obtido (`actual`).
-- Exige `Eq a` (para comparar com `==`) e `Show a` (para mostrar os valores em texto se falhar).
assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
  | expected == actual = putStrLn ("[OK] " ++ label) -- Se forem iguais, imprime sucesso
  | otherwise = error $ "[FALHOU] " ++ label        -- Se forem diferentes, lança erro e pára os testes
      ++ " | esperado=" ++ show expected
      ++ " | obtido=" ++ show actual

-- Grupo de testes 1: valida regras básicas de um jogo (desfecho, pontos e soma de golos).
testResultadosEPontos :: IO ()
testResultadosEPontos = do
  let j1 = Jogo 101 1 1 2 2 1 -- Cria um jogo de exemplo com vitória da casa (2-1)
  let j2 = Jogo 103 1 5 6 1 1 -- Cria um jogo de exemplo com empate (1-1)
  assertEqual "resultado vitoria casa" VitoriaCasa (resultadoJogo j1) -- Verifica se 2-1 dá `VitoriaCasa`
  assertEqual "pontos casa na vitoria" 3 (pontosObtidosCasa j1)        -- Verifica se casa ganha 3 pts na vitória
  assertEqual "pontos fora na derrota" 0 (pontosObtidosFora j1)        -- Verifica se fora ganha 0 pts na derrota
  assertEqual "resultado empate" Empate (resultadoJogo j2)             -- Verifica se 1-1 dá `Empate`
  assertEqual "total golos jogo" 3 (totalGolosJogo j1)                 -- Verifica se 2 + 1 = 3 golos no jogo

-- Grupo de testes 2: valida as funções recursivas de pesquisa e filtragem sobre listas.
testPesquisaEFiltragemRec :: IO ()
testPesquisaEFiltragemRec = do
  assertEqual "equipa existente (Id 1)" True (existeEquipaRec 1 equipasTeste)                 -- Confirma que Id 1 existe
  assertEqual "equipa inexistente (Id 99)" False (existeEquipaRec 99 equipasTeste)            -- Confirma que Id 99 não existe
  assertEqual "jogos disputados pelo Benfica" 3 (length (jogosDaEquipaRec 1 jogosTeste))      -- SL Benfica (Id 1) participou em 3 jogos
  assertEqual "jogos da 1a jornada" 3 (length (jogosDaJornadaRec 1 jogosTeste))               -- A jornada 1 tem 3 jogos
  assertEqual "vitorias do FC Porto" 2 (contarVitoriasRec 2 jogosTeste)                       -- FC Porto (Id 2) ganhou 2 jogos (J104 e J109)

-- Grupo de testes 3: valida o cálculo agregado da liga, a tabela final, desempates e ordenação.
testTabelaEOrdenacaoRec :: IO ()
testTabelaEOrdenacaoRec = do
  assertEqual "total de golos na liga (acumulador)" 26 (totalGolosLigaRec jogosTeste)        -- Soma recursiva com acumulador dos golos dos 9 jogos = 26
  let tabela = calcularTabelaFinal equipasTeste jogosTeste                                    -- Constrói, atualiza e ordena a tabela classificativa
  assertEqual "equipas invictas (Sporting e Benfica)" 2 (length (equipasInvictasRec tabela)) -- Só 2 equipas têm 0 derrotas (Sporting CP e SL Benfica)
  case tabela of                                                                              -- Faz pattern matching ao 1.º elemento (`lider`) da lista ordenada
    (lider:_) -> do
      assertEqual "lider da tabela (Sporting CP por saldo +4)" 3 (equipaRef lider)            -- Sporting CP (Id 3) e Benfica têm 7 pts, mas Sporting tem DG +4 (> +2)
      assertEqual "pontos do lider" 7 (totalPontos lider)                                     -- Líder tem 7 pontos (2V + 1E)
      assertEqual "diferenca de golos do lider" 4 (diferencaGolos lider)                      -- Líder tem 7 GM - 3 GS = +4 de diferença de golos
    [] -> error "[FALHOU] tabela vazia inesperada"                                            -- Caso de segurança caso a tabela viesse vazia

-- Ponto de entrada do executável de testes (`cabal test` ou `runghc test/TestMain.hs`).
main :: IO ()
main = do
  configureEncoding                                                                           -- Prepara UTF-8 antes de imprimir texto
  putStrLn "=== Testes Unitarios do Sistema de Gestao de Liga Desportiva (Fase 1) ==="       -- Cabeçalho visual no terminal
  testResultadosEPontos                                                                       -- Corre o 1.º grupo de asserções
  testPesquisaEFiltragemRec                                                                   -- Corre o 2.º grupo de asserções
  testTabelaEOrdenacaoRec                                                                     -- Corre o 3.º grupo de asserções
  putStrLn "Todos os testes da Fase 1 passaram com sucesso."                                  -- Só é alcançado se nenhum `assertEqual` disparar `error`
