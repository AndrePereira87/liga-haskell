module Domain where

import Data.List (find)
import Model

-- ============================================================================
-- REGRAS PURAS BASE (Mantidas da Fase 1)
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

-- | Critério de desempate desportivo com Guards:
-- 1. Mais pontos
-- 2. Maior diferença de golos
-- 3. Mais golos marcados
melhorClassificada :: LinhaTabela -> LinhaTabela -> Bool
melhorClassificada a b
  | totalPontos a /= totalPontos b       = totalPontos a > totalPontos b
  | diferencaGolos a /= diferencaGolos b = diferencaGolos a > diferencaGolos b
  | otherwise                            = golosMarcados a >= golosMarcados b

-- ============================================================================
-- PARTE DO ANDRÉ: Pesquisas Seguras (Maybe) e Validações Explícitas (Either)
-- ============================================================================

-- | [FASE 2 - MUDADO: substitui procurarEquipaRec usando find]
-- Procura uma equipa pelo seu Id usando a função de ordem superior `find`.
-- Devolve Nothing se não existir, evitando erros em tempo de execução.
procurarEquipa :: Id -> [Equipa] -> Maybe Equipa
procurarEquipa targetId = find (\e -> idEquipa e == targetId)

-- | [FASE 2 - ADICIONADO]
-- Valida que não existem equipas com o mesmo Id na lista de equipas inscritas.
-- Devolve Left (EquipaDuplicada id) ao encontrar o primeiro Id repetido.
validarEquipas :: [Equipa] -> Either ErroDominio [Equipa]
validarEquipas equipas = aux [] equipas
  where
    aux :: [Id] -> [Equipa] -> Either ErroDominio [Equipa]
    aux _ [] = Right equipas
    aux vistos (e:es)
      | idEquipa e `elem` vistos = Left (EquipaDuplicada (idEquipa e))
      | otherwise                = aux (idEquipa e : vistos) es

-- | [FASE 2 - ADICIONADO]
-- Valida um único jogo face às regras de domínio e à lista de equipas inscritas:
-- 1. Golos não podem ser negativos;
-- 2. Uma equipa não pode jogar contra si própria;
-- 3. Ambas as equipas têm de existir;
-- 4. Ambas as equipas têm de pertencer à mesma divisão.
validarJogo :: [Equipa] -> Jogo -> Either ErroDominio Jogo
validarJogo equipas j
  | golosCasa j < 0 || golosFora j < 0 = Left (GolosInvalidos (idJogo j))
  | idCasa j == idFora j               = Left (JogoMesmaEquipa (idJogo j))
  | otherwise =
      case procurarEquipa (idCasa j) equipas of
        Nothing -> Left (EquipaInexistente (idCasa j))
        Just eqCasa ->
          case procurarEquipa (idFora j) equipas of
            Nothing -> Left (EquipaInexistente (idFora j))
            Just eqFora
              | divisao eqCasa /= divisao eqFora ->
                  Left (DivisoesIncompativeis (idCasa j) (idFora j))
              | otherwise -> Right j

-- | [FASE 2 - ADICIONADO]
-- Valida toda a lista de jogos, parando e devolvendo o primeiro erro encontrado (Left).
validarListaJogos :: [Equipa] -> [Jogo] -> Either ErroDominio [Jogo]
validarListaJogos _ [] = Right []
validarListaJogos equipas (j:js) =
  case validarJogo equipas j of
    Left err -> Left err
    Right jValido ->
      case validarListaJogos equipas js of
        Left err    -> Left err
        Right resto -> Right (jValido : resto)

-- | [FASE 2 - ADICIONADO]
-- Versão segura do cálculo da tabela classificativa:
-- só calcula e ordena a tabela depois de validar equipas e jogos com Either.
calcularTabelaSegura :: [Equipa] -> [Jogo] -> Either ErroDominio [LinhaTabela]
calcularTabelaSegura equipas jogos =
  case validarEquipas equipas of
    Left err -> Left err
    Right equipasValidas ->
      case validarListaJogos equipasValidas jogos of
        Left err          -> Left err
        Right jogosValidos -> Right (calcularTabelaFinal equipasValidas jogosValidos)

-- ============================================================================
-- PARTE DO RODRIGO: HOFs, map, filter, any, all e Composição Funcional (. e $)
-- ============================================================================

-- | [FASE 2 - ADICIONADO]
-- Função de ordem superior genérica para filtrar jogos segundo qualquer predicado.
filtrarJogos :: (Jogo -> Bool) -> [Jogo] -> [Jogo]
filtrarJogos = filter

-- | [FASE 2 - ADICIONADO]
-- Função de ordem superior genérica para filtrar equipas segundo qualquer predicado.
filtrarEquipas :: (Equipa -> Bool) -> [Equipa] -> [Equipa]
filtrarEquipas = filter

-- | [FASE 2 - MUDADO: substitui existeEquipaRec usando any e composição (.)]
-- Verifica se alguma equipa da lista possui o Id indicado.
existeEquipa :: Id -> [Equipa] -> Bool
existeEquipa targetId = any ((== targetId) . idEquipa)

-- | [FASE 2 - MUDADO: substitui jogosDaEquipaRec usando filtrarJogos e lambda]
-- Seleciona todos os jogos em que a equipa participou (como visitada ou visitante).
jogosDaEquipa :: Id -> [Jogo] -> [Jogo]
jogosDaEquipa targetId = filtrarJogos (\j -> idCasa j == targetId || idFora j == targetId)

-- | [FASE 2 - MUDADO: substitui jogosDaJornadaRec usando filtrarJogos e composição]
-- Seleciona todos os jogos disputados numa determinada jornada.
jogosDaJornada :: Jornada -> [Jogo] -> [Jogo]
jogosDaJornada numJornada = filtrarJogos ((== numJornada) . jornada)

-- | [FASE 2 - ADICIONADO]
-- Filtra as equipas pertencentes a uma determinada divisão (PrimeiraLiga / SegundaLiga).
equipasDaDivisao :: Divisao -> [Equipa] -> [Equipa]
equipasDaDivisao divAlvo = filtrarEquipas ((== divAlvo) . divisao)

-- | [FASE 2 - MUDADO: substitui equipasInvictasRec usando filter e composição]
-- Seleciona as linhas da tabela correspondentes a equipas com zero derrotas.
equipasInvictas :: [LinhaTabela] -> [LinhaTabela]
equipasInvictas = filter ((== 0) . derrotas)

-- | [FASE 2 - ADICIONADO]
-- Seleciona os jogos com 4 ou mais golos marcados no total (goleadas / jogos abertos).
jogosComGoleada :: [Jogo] -> [Jogo]
jogosComGoleada = filtrarJogos ((>= 4) . totalGolosJogo)

-- | [FASE 2 - MUDADO: substitui contarVitoriasRec usando composição (length . filtrarJogos)]
-- Conta quantas vitórias uma equipa alcançou nos jogos fornecidos.
contarVitorias :: Id -> [Jogo] -> Int
contarVitorias targetId =
  length . filtrarJogos (\j -> (idCasa j == targetId && resultadoJogo j == VitoriaCasa)
                            || (idFora j == targetId && resultadoJogo j == VitoriaFora))

-- | [FASE 2 - ADICIONADO]
-- Pipeline com map e composição: extrai os nomes das equipas invictas na tabela.
nomesEquipasInvictas :: [Equipa] -> [LinhaTabela] -> [Nome]
nomesEquipasInvictas equipas = map obterNome . equipasInvictas
  where
    obterNome :: LinhaTabela -> Nome
    obterNome linha = case procurarEquipa (equipaRef linha) equipas of
      Just eq -> nomeEquipa eq
      Nothing -> "Equipa #" ++ show (equipaRef linha)

-- | [FASE 2 - ADICIONADO]
-- Verifica com `all` se todas as equipas da tabela já disputaram pelo menos um jogo.
todasJogaram :: [LinhaTabela] -> Bool
todasJogaram = all ((> 0) . jogosDisputados)

-- ============================================================================
-- PARTE DO HUGO: Folds (foldl, foldr), Pipelines da Tabela e Estatísticas (Maybe)
-- ============================================================================

-- | [FASE 2 - MUDADO: substitui totalGolosLigaRec usando foldr]
-- Calcula o total de golos marcados em todo o campeonato reduzindo a lista com foldr.
totalGolosLiga :: [Jogo] -> Golos
totalGolosLiga = foldr (\j acc -> totalGolosJogo j + acc) 0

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

-- | [FASE 2 - MUDADO: substitui aplicarJogoNaTabelaRec usando map]
-- Aplica o resultado de um jogo às duas equipas intervenientes mapeando a tabela.
aplicarJogoNaTabela :: Jogo -> [LinhaTabela] -> [LinhaTabela]
aplicarJogoNaTabela j = map atualizarSeParticipa
  where
    atualizarSeParticipa :: LinhaTabela -> LinhaTabela
    atualizarSeParticipa l
      | equipaRef l == idCasa j = atualizarLinhaCasa j l
      | equipaRef l == idFora j = atualizarLinhaFora j l
      | otherwise               = l

-- | [FASE 2 - MUDADO: substitui inicializarTabelaRec usando map e composição]
-- Constrói a tabela inicial em branco a partir da lista de equipas inscritas.
inicializarTabela :: [Equipa] -> [LinhaTabela]
inicializarTabela = map (linhaInicial . idEquipa)

-- | [FASE 2 - MUDADO: substitui processarJogosRec usando foldl]
-- Processa a lista de jogos com foldl, acumulando as atualizações na tabela classificativa.
processarJogos :: [Jogo] -> [LinhaTabela] -> [LinhaTabela]
processarJogos jogos tabelaInicial = foldl (\tab j -> aplicarJogoNaTabela j tab) tabelaInicial jogos

-- | [FASE 1 MANTIDA - recursão genuína de inserção, renomeada de inserirOrdenadoRec]
-- Insere uma LinhaTabela na posição correta de uma lista já ordenada (Insertion Sort).
inserirOrdenado :: LinhaTabela -> [LinhaTabela] -> [LinhaTabela]
inserirOrdenado x [] = [x]
inserirOrdenado x (y:ys)
  | melhorClassificada x y = x : y : ys
  | otherwise              = y : inserirOrdenado x ys

-- | [FASE 2 - MUDADO: substitui ordenarTabelaRec usando foldr inserirOrdenado []]
-- Ordena a tabela classificativa usando o padrão clássico de Insertion Sort com foldr.
ordenarTabela :: [LinhaTabela] -> [LinhaTabela]
ordenarTabela = foldr inserirOrdenado []

-- | [FASE 2 - MUDADO: pipeline funcional com aplicação $]
-- Calcula a tabela classificativa final ordenada a partir das equipas e dos jogos realizados.
calcularTabelaFinal :: [Equipa] -> [Jogo] -> [LinhaTabela]
calcularTabelaFinal equipas jogos =
  ordenarTabela $ processarJogos jogos $ inicializarTabela equipas

-- | [FASE 2 - ADICIONADO]
-- Calcula a média de golos por jogo. Devolve Nothing se a lista de jogos estiver vazia
-- (tratamento seguro com Maybe para evitar divisão por zero).
mediaGolosLiga :: [Jogo] -> Maybe Double
mediaGolosLiga []    = Nothing
mediaGolosLiga jogos =
  Just (fromIntegral (totalGolosLiga jogos) / fromIntegral (length jogos))

-- | [FASE 2 - ADICIONADO]
-- Calcula a média de golos de uma jornada específica combinando filtragem e média via composição.
mediaGolosJornada :: Jornada -> [Jogo] -> Maybe Double
mediaGolosJornada numJornada = mediaGolosLiga . jogosDaJornada numJornada

-- | [FASE 2 - ADICIONADO]
-- Devolve com segurança (Maybe) o primeiro classificado de uma tabela já ordenada.
liderTabela :: [LinhaTabela] -> Maybe LinhaTabela
liderTabela []    = Nothing
liderTabela (l:_) = Just l

-- | [FASE 2 - ADICIONADO]
-- Encontra a linha da equipa com mais golos marcados usando foldl seguro (Nothing se tabela vazia).
melhorAtaque :: [LinhaTabela] -> Maybe LinhaTabela
melhorAtaque []     = Nothing
melhorAtaque (l:ls) =
  Just (foldl (\melhor atual -> if golosMarcados atual > golosMarcados melhor then atual else melhor) l ls)

-- | [FASE 2 - ADICIONADO]
-- Encontra a linha da equipa com menos golos sofridos usando foldl seguro (Nothing se tabela vazia).
melhorDefesa :: [LinhaTabela] -> Maybe LinhaTabela
melhorDefesa []     = Nothing
melhorDefesa (l:ls) =
  Just (foldl (\melhor atual -> if golosSofridos atual < golosSofridos melhor then atual else melhor) l ls)
