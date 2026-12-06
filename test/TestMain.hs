-- Declara o módulo principal executável deste ficheiro de testes (o ponto de entrada é a função `main`).
module Main where

-- Importa todas as funções puras, HOFs, folds e validações da lógica de negócio (src/Domain.hs).
import Domain
-- Importa utilitários para configurar a codificação de texto para UTF-8 (necessário no Windows para acentos).
import GHC.IO.Encoding (setLocaleEncoding, utf8)
-- Importa os tipos de dados do modelo: Equipa, Jogo, LinhaTabela, Resultado, Divisao, ErroDominio (src/Model.hs).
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

-- Grupo de testes 1 (Fase 1): valida regras básicas de um jogo (desfecho, pontos e soma de golos).
testResultadosEPontos :: IO ()
testResultadosEPontos = do
  let j1 = Jogo 101 1 1 2 2 1 -- Cria um jogo de exemplo com vitória da casa (2-1)
  let j2 = Jogo 103 1 5 6 1 1 -- Cria um jogo de exemplo com empate (1-1)
  assertEqual "resultado vitoria casa" VitoriaCasa (resultadoJogo j1) -- Verifica se 2-1 dá `VitoriaCasa`
  assertEqual "pontos casa na vitoria" 3 (pontosObtidosCasa j1)        -- Verifica se casa ganha 3 pts na vitória
  assertEqual "pontos fora na derrota" 0 (pontosObtidosFora j1)        -- Verifica se fora ganha 0 pts na derrota
  assertEqual "resultado empate" Empate (resultadoJogo j2)             -- Verifica se 1-1 dá `Empate`
  assertEqual "total golos jogo" 3 (totalGolosJogo j1)                 -- Verifica se 2 + 1 = 3 golos no jogo

-- [FASE 2 - MUDADO: atualizado de testPesquisaEFiltragemRec para testar HOFs, map, filter, any e composição]
-- Grupo de testes 2 (Fase 2): valida pesquisas, HOFs e pipelines declarativos sobre equipas e jogos.
testHOFsEPipelines :: IO ()
testHOFsEPipelines = do
  assertEqual "equipa existente (Id 1)" True (existeEquipa 1 equipasTeste)
  assertEqual "equipa inexistente (Id 99)" False (existeEquipa 99 equipasTeste)
  assertEqual "procurarEquipa existente" (Just "SL Benfica") (fmap nomeEquipa (procurarEquipa 1 equipasTeste))
  assertEqual "procurarEquipa inexistente" Nothing (procurarEquipa 99 equipasTeste)
  assertEqual "jogos disputados pelo Benfica" 3 (length (jogosDaEquipa 1 equipasTesteJogos))
  assertEqual "jogos da 1a jornada" 3 (length (jogosDaJornada 1 jogosTeste))
  assertEqual "equipas da PrimeiraLiga" 6 (length (equipasDaDivisao PrimeiraLiga equipasTeste))
  assertEqual "equipas da SegundaLiga" 0 (length (equipasDaDivisao SegundaLiga equipasTeste))
  assertEqual "jogos com goleada (>= 4 golos)" 2 (length (jogosComGoleada jogosTeste))
  assertEqual "vitorias do FC Porto" 2 (contarVitorias 2 jogosTeste)
  let tabela = calcularTabelaFinal equipasTeste jogosTeste
  assertEqual "nomes das equipas invictas" ["Sporting CP", "SL Benfica"] (nomesEquipasInvictas equipasTeste tabela)
  assertEqual "todas as equipas jogaram" True (todasJogaram tabela)
  where
    equipasTesteJogos = jogosTeste

-- [FASE 2 - MUDADO / ADICIONADO]
-- Grupo de testes 3 (Fase 2): valida folds (foldl/foldr), estatísticas Maybe e casos limite.
testFoldsEstatisticaECasosLimite :: IO ()
testFoldsEstatisticaECasosLimite = do
  -- Casos normais com foldr/foldl e Maybe
  assertEqual "total de golos na liga (foldr)" 26 (totalGolosLiga jogosTeste)
  assertEqual "media de golos na jornada 1" (Just 3.0) (mediaGolosJornada 1 jogosTeste)
  let tabela = calcularTabelaFinal equipasTeste jogosTeste
  assertEqual "equipas invictas (filter)" 2 (length (equipasInvictas tabela))
  assertEqual "lider da tabela (Just Sporting CP)" (Just 3) (fmap equipaRef (liderTabela tabela))
  assertEqual "melhor ataque (Just Sporting CP)" (Just 3) (fmap equipaRef (melhorAtaque tabela))
  assertEqual "melhor defesa (Just Sporting CP)" (Just 3) (fmap equipaRef (melhorDefesa tabela))
  assertEqual "calcularTabelaSegura devolve Right tabela" (Right tabela) (calcularTabelaSegura equipasTeste jogosTeste)

  -- Casos limite (listas vazias, 0 jogos, desempates)
  assertEqual "media golos com 0 jogos -> Nothing" Nothing (mediaGolosLiga [])
  assertEqual "media golos jornada inexistente -> Nothing" Nothing (mediaGolosJornada 99 jogosTeste)
  assertEqual "lider de tabela vazia -> Nothing" Nothing (liderTabela [])
  assertEqual "melhor ataque de tabela vazia -> Nothing" Nothing (melhorAtaque [])
  assertEqual "melhor defesa de tabela vazia -> Nothing" Nothing (melhorDefesa [])
  let tabelaSemJogos = calcularTabelaFinal equipasTeste []
  assertEqual "tabela com 0 jogos -> todasJogaram False" False (todasJogaram tabelaSemJogos)
  let eqDesempate = take 3 equipasTeste
  let jogosDesempate = [Jogo 301 1 1 3 3 3, Jogo 302 2 2 3 1 1]
  assertEqual "desempate por golos marcados (GM 3 > GM 1)" [3, 1, 2] (map equipaRef (calcularTabelaFinal eqDesempate jogosDesempate))

-- [FASE 2 - ADICIONADO]
-- Grupo de testes 4 (Fase 2): valida todos os casos de erro explícitos com Either ErroDominio.
testValidacoesEErros :: IO ()
testValidacoesEErros = do
  let equipasDuplicadas = Equipa 1 "Clube Repetido" "Porto" PrimeiraLiga : equipasTeste
  assertEqual "erro equipa duplicada" (Left (EquipaDuplicada 1)) (validarEquipas equipasDuplicadas)

  let jogoGolosNeg = Jogo 201 1 1 2 (-1) 2
  assertEqual "erro golos negativos" (Left (GolosInvalidos 201)) (validarJogo equipasTeste jogoGolosNeg)

  let jogoMesmaEq = Jogo 202 1 3 3 1 1
  assertEqual "erro jogo com a mesma equipa" (Left (JogoMesmaEquipa 202)) (validarJogo equipasTeste jogoMesmaEq)

  let jogoEqInexistente = Jogo 203 1 1 99 2 0
  assertEqual "erro equipa inexistente" (Left (EquipaInexistente 99)) (validarJogo equipasTeste jogoEqInexistente)

  let equipasMistas = equipasTeste ++ [Equipa 7 "Academica" "Coimbra" SegundaLiga]
  let jogoDivDif = Jogo 204 1 1 7 2 1
  assertEqual "erro divisoes incompativeis" (Left (DivisoesIncompativeis 1 7)) (validarJogo equipasMistas jogoDivDif)

  assertEqual "calcularTabelaSegura propaga erro Left" (Left (GolosInvalidos 201)) (calcularTabelaSegura equipasTeste (jogosTeste ++ [jogoGolosNeg]))

-- Ponto de entrada do executável de testes (`cabal test` ou `runghc test/TestMain.hs`).
main :: IO ()
main = do
  configureEncoding -- Prepara UTF-8 antes de imprimir texto
  putStrLn "=== Testes Unitarios do Sistema de Gestao de Liga Desportiva (Fase 2) ==="
  testResultadosEPontos
  testHOFsEPipelines
  testFoldsEstatisticaECasosLimite
  testValidacoesEErros
  putStrLn "Todos os testes da Fase 2 passaram com sucesso."
