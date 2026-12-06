module Domain where

import Data.List (find)
import Model

-- ============================================================================
-- REGRAS PURAS BASE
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
-- PESQUISAS SEGURAS (Maybe) E VALIDAÇÕES EXPLÍCITAS (Either)
-- ============================================================================

-- | Procura uma equipa pelo seu Id usando a função de ordem superior `find`.
-- Devolve Nothing se não existir, evitando erros em tempo de execução.
procurarEquipa :: Id -> [Equipa] -> Maybe Equipa
procurarEquipa targetId = find (\e -> idEquipa e == targetId)

-- | Valida que não existem equipas com o mesmo Id na lista de equipas inscritas.
-- Devolve Left (EquipaDuplicada id) ao encontrar o primeiro Id repetido.
validarEquipas :: [Equipa] -> Either ErroDominio [Equipa]
validarEquipas equipas = aux [] equipas
  where
    aux :: [Id] -> [Equipa] -> Either ErroDominio [Equipa]
    aux _ [] = Right equipas
    aux vistos (e:es)
      | idEquipa e `elem` vistos = Left (EquipaDuplicada (idEquipa e))
      | otherwise                = aux (idEquipa e : vistos) es

-- | Valida um único jogo face às regras de domínio e à lista de equipas inscritas:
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

-- | Valida toda a lista de jogos, parando e devolvendo o primeiro erro encontrado (Left).
validarListaJogos :: [Equipa] -> [Jogo] -> Either ErroDominio [Jogo]
validarListaJogos _ [] = Right []
validarListaJogos equipas (j:js) =
  case validarJogo equipas j of
    Left err -> Left err
    Right jValido ->
      case validarListaJogos equipas js of
        Left err    -> Left err
        Right resto -> Right (jValido : resto)

-- | Versão segura do cálculo da tabela classificativa:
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
-- FUNÇÕES DE ORDEM SUPERIOR (HOFs), map, filter, any, all E COMPOSIÇÃO (. e $)
-- ============================================================================

-- | Função de ordem superior genérica para filtrar jogos segundo qualquer predicado.
filtrarJogos :: (Jogo -> Bool) -> [Jogo] -> [Jogo]
filtrarJogos = filter

-- | Função de ordem superior genérica para filtrar equipas segundo qualquer predicado.
filtrarEquipas :: (Equipa -> Bool) -> [Equipa] -> [Equipa]
filtrarEquipas = filter

-- | Verifica se alguma equipa da lista possui o Id indicado.
existeEquipa :: Id -> [Equipa] -> Bool
existeEquipa targetId = any ((== targetId) . idEquipa)

-- | Seleciona todos os jogos em que a equipa participou (como visitada ou visitante).
jogosDaEquipa :: Id -> [Jogo] -> [Jogo]
jogosDaEquipa targetId = filtrarJogos (\j -> idCasa j == targetId || idFora j == targetId)

-- | Seleciona todos os jogos disputados numa determinada jornada.
jogosDaJornada :: Jornada -> [Jogo] -> [Jogo]
jogosDaJornada numJornada = filtrarJogos ((== numJornada) . jornada)

-- | Filtra as equipas pertencentes a uma determinada divisão (PrimeiraLiga / SegundaLiga).
equipasDaDivisao :: Divisao -> [Equipa] -> [Equipa]
equipasDaDivisao divAlvo = filtrarEquipas ((== divAlvo) . divisao)

-- | Seleciona as linhas da tabela correspondentes a equipas com zero derrotas.
equipasInvictas :: [LinhaTabela] -> [LinhaTabela]
equipasInvictas = filter ((== 0) . derrotas)

-- | Seleciona os jogos com 4 ou mais golos marcados no total (goleadas / jogos abertos).
jogosComGoleada :: [Jogo] -> [Jogo]
jogosComGoleada = filtrarJogos ((>= 4) . totalGolosJogo)

-- | Conta quantas vitórias uma equipa alcançou nos jogos fornecidos.
contarVitorias :: Id -> [Jogo] -> Int
contarVitorias targetId =
  length . filtrarJogos (\j -> (idCasa j == targetId && resultadoJogo j == VitoriaCasa)
                            || (idFora j == targetId && resultadoJogo j == VitoriaFora))

-- | Pipeline com map e composição: extrai os nomes das equipas invictas na tabela.
nomesEquipasInvictas :: [Equipa] -> [LinhaTabela] -> [Nome]
nomesEquipasInvictas equipas = map obterNome . equipasInvictas
  where
    obterNome :: LinhaTabela -> Nome
    obterNome linha = case procurarEquipa (equipaRef linha) equipas of
      Just eq -> nomeEquipa eq
      Nothing -> "Equipa #" ++ show (equipaRef linha)

-- | Verifica com `all` se todas as equipas da tabela já disputaram pelo menos um jogo.
todasJogaram :: [LinhaTabela] -> Bool
todasJogaram = all ((> 0) . jogosDisputados)

-- ============================================================================
-- FOLDS (foldl, foldr), PIPELINES DA TABELA E ESTATÍSTICAS (Maybe)
-- ============================================================================

-- | Calcula o total de golos marcados em todo o campeonato reduzindo a lista com foldr.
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

-- | Aplica o resultado de um jogo às duas equipas intervenientes mapeando a tabela.
aplicarJogoNaTabela :: Jogo -> [LinhaTabela] -> [LinhaTabela]
aplicarJogoNaTabela j = map atualizarSeParticipa
  where
    atualizarSeParticipa :: LinhaTabela -> LinhaTabela
    atualizarSeParticipa l
      | equipaRef l == idCasa j = atualizarLinhaCasa j l
      | equipaRef l == idFora j = atualizarLinhaFora j l
      | otherwise               = l

-- | Constrói a tabela inicial em branco a partir da lista de equipas inscritas.
inicializarTabela :: [Equipa] -> [LinhaTabela]
inicializarTabela = map (linhaInicial . idEquipa)

-- | Processa a lista de jogos com foldl, acumulando as atualizações na tabela classificativa.
processarJogos :: [Jogo] -> [LinhaTabela] -> [LinhaTabela]
processarJogos jogos tabelaInicial = foldl (\tab j -> aplicarJogoNaTabela j tab) tabelaInicial jogos

-- | Insere uma LinhaTabela na posição correta de uma lista já ordenada (Insertion Sort).
inserirOrdenado :: LinhaTabela -> [LinhaTabela] -> [LinhaTabela]
inserirOrdenado x [] = [x]
inserirOrdenado x (y:ys)
  | melhorClassificada x y = x : y : ys
  | otherwise              = y : inserirOrdenado x ys

-- | Ordena a tabela classificativa usando o padrão clássico de Insertion Sort com foldr.
ordenarTabela :: [LinhaTabela] -> [LinhaTabela]
ordenarTabela = foldr inserirOrdenado []

-- | Calcula a tabela classificativa final ordenada a partir das equipas e dos jogos realizados.
calcularTabelaFinal :: [Equipa] -> [Jogo] -> [LinhaTabela]
calcularTabelaFinal equipas jogos =
  ordenarTabela $ processarJogos jogos $ inicializarTabela equipas

-- | Calcula a média de golos por jogo. Devolve Nothing se a lista de jogos estiver vazia
-- (tratamento seguro com Maybe para evitar divisão por zero).
mediaGolosLiga :: [Jogo] -> Maybe Double
mediaGolosLiga []    = Nothing
mediaGolosLiga jogos =
  Just (fromIntegral (totalGolosLiga jogos) / fromIntegral (length jogos))

-- | Calcula a média de golos de uma jornada específica combinando filtragem e média via composição.
mediaGolosJornada :: Jornada -> [Jogo] -> Maybe Double
mediaGolosJornada numJornada = mediaGolosLiga . jogosDaJornada numJornada

-- | Devolve com segurança (Maybe) o primeiro classificado de uma tabela já ordenada.
liderTabela :: [LinhaTabela] -> Maybe LinhaTabela
liderTabela []    = Nothing
liderTabela (l:_) = Just l

-- | Encontra a linha da equipa com mais golos marcados usando foldl seguro (Nothing se tabela vazia).
melhorAtaque :: [LinhaTabela] -> Maybe LinhaTabela
melhorAtaque []     = Nothing
melhorAtaque (l:ls) =
  Just (foldl (\melhor atual -> if golosMarcados atual > golosMarcados melhor then atual else melhor) l ls)

-- | Encontra a linha da equipa com menos golos sofridos usando foldl seguro (Nothing se tabela vazia).
melhorDefesa :: [LinhaTabela] -> Maybe LinhaTabela
melhorDefesa []     = Nothing
melhorDefesa (l:ls) =
  Just (foldl (\melhor atual -> if golosSofridos atual < golosSofridos melhor then atual else melhor) l ls)
