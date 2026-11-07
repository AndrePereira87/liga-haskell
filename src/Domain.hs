module Domain where

import Model

-- ============================================================================
-- PARTE DO RODRIGO: Regras de Domínio Puras e Recursão Estrutural
-- ============================================================================

-- | Determina o resultado desportivo de um jogo com recurso a Guards
resultadoJogo :: Jogo -> Resultado
resultadoJogo j
  | golosCasa j > golosFora j = VitoriaCasa
  | golosCasa j < golosFora j = VitoriaFora
  | otherwise                 = Empate

-- | Calcula os pontos obtidos pela equipa visitada (casa): 3 na vitória, 1 no empate, 0 na derrota
pontosObtidosCasa :: Jogo -> Pontos
pontosObtidosCasa j = case resultadoJogo j of
  VitoriaCasa -> 3
  Empate      -> 1
  VitoriaFora -> 0

-- | Calcula os pontos obtidos pela equipa visitante (fora): 3 na vitória, 1 no empate, 0 na derrota
pontosObtidosFora :: Jogo -> Pontos
pontosObtidosFora j = case resultadoJogo j of
  VitoriaFora -> 3
  Empate      -> 1
  VitoriaCasa -> 0

-- | Soma o total de golos apontados numa partida
totalGolosJogo :: Jogo -> Golos
totalGolosJogo j = golosCasa j + golosFora j

-- | Verifica recursivamente se uma equipa existe na lista pelo seu Id
-- Caso base: lista vazia ([]), a equipa não existe -> False
-- Caso recursivo: se o Id coincidir com a cabeça, termina com True; senão, recursão na cauda
existeEquipaRec :: Id -> [Equipa] -> Bool
existeEquipaRec _ [] = False
existeEquipaRec targetId (e:es)
  | idEquipa e == targetId = True
  | otherwise              = existeEquipaRec targetId es

-- | Procura recursivamente uma equipa pelo seu Id, devolvendo Maybe Equipa
-- Caso base: [] -> Nothing
-- Caso recursivo: (e:es) -> devolve Just e se coincidir, senão continua a pesquisa
procurarEquipaRec :: Id -> [Equipa] -> Maybe Equipa
procurarEquipaRec _ [] = Nothing
procurarEquipaRec targetId (e:es)
  | idEquipa e == targetId = Just e
  | otherwise              = procurarEquipaRec targetId es

-- | Filtra recursivamente todos os jogos em que uma determinada equipa participou (em casa ou fora)
-- Demonstra recursão estrutural de preservação de elementos com cons (:)
jogosDaEquipaRec :: Id -> [Jogo] -> [Jogo]
jogosDaEquipaRec _ [] = []
jogosDaEquipaRec targetId (j:js)
  | idCasa j == targetId || idFora j == targetId = j : jogosDaEquipaRec targetId js
  | otherwise                                    = jogosDaEquipaRec targetId js

-- | Conta recursivamente o número de vitórias que uma determinada equipa alcançou nos jogos disputados
contarVitoriasRec :: Id -> [Jogo] -> Int
contarVitoriasRec _ [] = 0
contarVitoriasRec targetId (j:js)
  | idCasa j == targetId && resultadoJogo j == VitoriaCasa = 1 + contarVitoriasRec targetId js
  | idFora j == targetId && resultadoJogo j == VitoriaFora = 1 + contarVitoriasRec targetId js
  | otherwise                                             = contarVitoriasRec targetId js

-- | Critério de desempate desportivo com Guards:
-- 1. Mais pontos
-- 2. Maior diferença de golos
-- 3. Mais golos marcados
melhorClassificada :: LinhaTabela -> LinhaTabela -> Bool
melhorClassificada a b
  | totalPontos a /= totalPontos b       = totalPontos a > totalPontos b
  | diferencaGolos a /= diferencaGolos b = diferencaGolos a > diferencaGolos b
  | otherwise                            = golosMarcados a >= golosMarcados b

-- | Insere recursivamente uma LinhaTabela na posição correta de uma lista ordenada (Insertion Sort)
-- Caso base: lista vazia ([]) -> [x]
-- Caso recursivo: se x for melhor classificada que y, insere à cabeça; senão recursão no resto
inserirOrdenadoRec :: LinhaTabela -> [LinhaTabela] -> [LinhaTabela]
inserirOrdenadoRec x [] = [x]
inserirOrdenadoRec x (y:ys)
  | melhorClassificada x y = x : y : ys
  | otherwise              = y : inserirOrdenadoRec x ys

-- | Ordena recursivamente uma tabela classificativa pelo algoritmo Insertion Sort
-- Caso base: lista vazia ([]) -> []
-- Caso recursivo: insere recursivamente a cabeça na cauda já ordenada
ordenarTabelaRec :: [LinhaTabela] -> [LinhaTabela]
ordenarTabelaRec []     = []
ordenarTabelaRec (x:xs) = inserirOrdenadoRec x (ordenarTabelaRec xs)

-- | Filtra recursivamente todos os jogos realizados numa determinada jornada
jogosDaJornadaRec :: Jornada -> [Jogo] -> [Jogo]
jogosDaJornadaRec _ [] = []
jogosDaJornadaRec numJornada (j:js)
  | jornada j == numJornada = j : jogosDaJornadaRec numJornada js
  | otherwise               = jogosDaJornadaRec numJornada js

-- | Filtra recursivamente as equipas invictas (com zero derrotas na tabela classificativa)
equipasInvictasRec :: [LinhaTabela] -> [LinhaTabela]
equipasInvictasRec [] = []
equipasInvictasRec (l:ls)
  | derrotas l == 0 = l : equipasInvictasRec ls
  | otherwise       = equipasInvictasRec ls

-- ============================================================================
-- PARTE DO HUGO: Recursão com Acumuladores e Processamento da Tabela
-- ============================================================================

-- | Calcula o total de golos marcados em todo o campeonato usando recursão de cauda (com acumulador)
totalGolosLigaRec :: [Jogo] -> Golos
totalGolosLigaRec jogos = aux 0 jogos
  where
    aux :: Golos -> [Jogo] -> Golos
    aux acc []     = acc
    aux acc (j:js) = aux (acc + totalGolosJogo j) js

-- | Atualiza imutavelmente a linha da tabela correspondente à equipa da casa após um jogo
atualizarLinhaCasa :: Jogo -> LinhaTabela -> LinhaTabela
atualizarLinhaCasa j linha =
  let gm  = golosMarcados linha + golosCasa j
      gs  = golosSofridos linha + golosFora j
      res = resultadoJogo j
      vit = if res == VitoriaCasa then vitorias linha + 1 else vitorias linha
      emp = if res == Empate      then empates linha + 1  else empates linha
      der = if res == VitoriaFora then derrotas linha + 1 else derrotas linha
      pts = totalPontos linha + pontosObtidosCasa j
  in linha
      { jogosDisputados = jogosDisputados linha + 1
      , vitorias        = vit
      , empates         = emp
      , derrotas        = der
      , golosMarcados   = gm
      , golosSofridos   = gs
      , diferencaGolos  = gm - gs
      , totalPontos     = pts
      }

-- | Atualiza imutavelmente a linha da tabela correspondente à equipa visitante após um jogo
atualizarLinhaFora :: Jogo -> LinhaTabela -> LinhaTabela
atualizarLinhaFora j linha =
  let gm  = golosMarcados linha + golosFora j
      gs  = golosSofridos linha + golosCasa j
      res = resultadoJogo j
      vit = if res == VitoriaFora then vitorias linha + 1 else vitorias linha
      emp = if res == Empate      then empates linha + 1  else empates linha
      der = if res == VitoriaCasa then derrotas linha + 1 else derrotas linha
      pts = totalPontos linha + pontosObtidosFora j
  in linha
      { jogosDisputados = jogosDisputados linha + 1
      , vitorias        = vit
      , empates         = emp
      , derrotas        = der
      , golosMarcados   = gm
      , golosSofridos   = gs
      , diferencaGolos  = gm - gs
      , totalPontos     = pts
      }

-- | Percorre recursivamente a tabela e aplica o resultado do jogo às duas equipas intervenientes
aplicarJogoNaTabelaRec :: Jogo -> [LinhaTabela] -> [LinhaTabela]
aplicarJogoNaTabelaRec _ [] = []
aplicarJogoNaTabelaRec j (l:ls)
  | equipaRef l == idCasa j = atualizarLinhaCasa j l : aplicarJogoNaTabelaRec j ls
  | equipaRef l == idFora j = atualizarLinhaFora j l : aplicarJogoNaTabelaRec j ls
  | otherwise               = l : aplicarJogoNaTabelaRec j ls

-- | Constrói recursivamente a tabela inicial em branco a partir da lista de equipas inscritas
inicializarTabelaRec :: [Equipa] -> [LinhaTabela]
inicializarTabelaRec []     = []
inicializarTabelaRec (e:es) = linhaInicial (idEquipa e) : inicializarTabelaRec es

-- | Processa recursivamente uma lista de jogos, acumulando os resultados na tabela classificativa
processarJogosRec :: [Jogo] -> [LinhaTabela] -> [LinhaTabela]
processarJogosRec [] tabela     = tabela
processarJogosRec (j:js) tabela = processarJogosRec js (aplicarJogoNaTabelaRec j tabela)

-- | Calcula a tabela classificativa final ordenada a partir das equipas e dos jogos realizados
calcularTabelaFinal :: [Equipa] -> [Jogo] -> [LinhaTabela]
calcularTabelaFinal equipas jogos =
  let tabelaZero       = inicializarTabelaRec equipas
      tabelaAtualizada = processarJogosRec jogos tabelaZero
  in ordenarTabelaRec tabelaAtualizada
