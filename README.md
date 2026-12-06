# Sistema de Gestão de Liga Desportiva e Torneios em Haskell

Projeto semestral desenvolvido no âmbito da unidade curricular de **Programação Funcional**.

## Identificação da Equipa
- **André Tomás Pereira** (`al81393@alunos.utad.pt`)
- **Rodrigo Pereira Alves** (`pocas.alves@gmail.com`)
- **Hugo Daniel Sousa Lázaro**

---

## 1. Objetivo e Descrição do Projeto
O projeto consiste na conceção e implementação de um sistema funcional puro para gerir uma **Liga Desportiva / Torneio**, permitindo representar equipas, jornadas e jogos disputados, validar regras de integridade do domínio, calcular estatísticas desportivas e gerar automaticamente a **tabela classificativa ordenada** segundo os critérios regulamentares oficiais.

A arquitetura segue o princípio **Functional Core / Imperative Shell**, isolando todas as regras de negócio, validações e pipelines de transformação em módulos puros (`Model` e `Domain`) e reservando os efeitos secundários (`IO`) exclusivamente para a demonstração e execução de testes (`Main` e `TestMain`).

---

## 2. Estrutura do Projeto (Fase 2)

```text
liga-haskell/
├── app/
│   └── Main.hs              # Camada IO: demonstração da tabela, estatísticas e validações
├── src/
│   ├── Model.hs             # Tipos algébricos (Equipa, Jogo, LinhaTabela, ErroDominio, etc.)
│   └── Domain.hs            # Funções puras, HOFs, map/filter/fold, composição, Maybe e Either
├── test/
│   └── TestMain.hs          # Testes unitários: casos normais, casos limite e erros (Either)
├── cabal.project
├── liga-haskell.cabal
└── README.md
```

---

## 3. Evolução da Fase 1 para a Fase 2

### Fase 1 — Modelação e Núcleo Recursivo
1. **Sinónimos de Tipo (`type`)**: `Id`, `Nome`, `Cidade`, `Golos`, `Pontos`, `Jornada`.
2. **Tipos Algébricos Soma (`data`)**: `Resultado` (`VitoriaCasa | VitoriaFora | Empate`) e `Divisao` (`PrimeiraLiga | SegundaLiga`).
3. **Registos (`record syntax`)**: `Equipa`, `Jogo` e `LinhaTabela`.
4. **Regras com *Guards* e *Pattern Matching***: `resultadoJogo`, `pontosObtidosCasa`, `pontosObtidosFora`, `melhorClassificada`.
5. **Recursão Estrutural e Acumuladores**: implementações iniciais `*Rec` substituídas na Fase 2 por abstrações funcionais de ordem superior.

### Fase 2 — Lógica Funcional, Ordem Superior, Folds e Tratamento de Erros
1. **Funções de Ordem Superior (HOFs)**:
   - `filtrarJogos :: (Jogo -> Bool) -> [Jogo] -> [Jogo]` e `filtrarEquipas :: (Equipa -> Bool) -> [Equipa] -> [Equipa]`.
   - Utilização de `map`, `filter`, `foldl`, `foldr`, `any`, `all`, `find` e `zipWith`.
2. **Pipelines e Composição Funcional (`.` e `$`)**:
   - Substituição das funções recursivas manuais (`existeEquipa`, `jogosDaEquipa`, `jogosDaJornada`, `equipasInvictas`, `contarVitorias`, `inicializarTabela`, `aplicarJogoNaTabela`, `processarJogos`, `totalGolosLiga`).
   - Ordenação com `ordenarTabela = foldr inserirOrdenado []`, mantendo apenas `inserirOrdenado` com recursão estrutural genuína.
   - Novas consultas funcionais: `equipasDaDivisao`, `jogosComGoleada`, `nomesEquipasInvictas`, `todasJogaram`.
3. **Ausência Segura (`Maybe`)**:
   - `procurarEquipa`, `mediaGolosLiga`, `mediaGolosJornada`, `liderTabela`, `melhorAtaque`, `melhorDefesa` (devolvem `Nothing` em listas vazias ou ausência de dados, evitando divisões por zero ou erros em runtime).
4. **Tratamento Explícito de Erros (`Either ErroDominio a`)**:
   - Novo tipo `ErroDominio` (`EquipaDuplicada`, `EquipaInexistente`, `JogoMesmaEquipa`, `GolosInvalidos`, `DivisoesIncompativeis`).
   - Validações puras em `validarEquipas`, `validarJogo`, `validarListaJogos` e `calcularTabelaSegura`.
5. **Testes Abrangentes ([TestMain.hs](test/TestMain.hs))**:
   - Casos normais (HOFs, pipelines, `foldl`/`foldr`, rankings).
   - Casos limite (0 jogos, listas vazias, jornada sem jogos, desempate por golos marcados).
   - Casos de erro (`Left` para todos os construtores de `ErroDominio`).

---

## 4. Instruções de Compilação e Execução

### Executar a Demonstração
Na raiz do projeto (`liga-haskell/`):
```powershell
runghc -Wall -isrc app/Main.hs
```

### Executar a Bateria de Testes Unitários
```powershell
runghc -Wall -isrc test/TestMain.hs
```

### Executar via Cabal
```powershell
cabal run liga-haskell
cabal test
```

---

## 5. Exemplo de Saída (Fase 2)

```text
======================================================================
   SISTEMA DE GESTAO DE LIGA DESPORTIVA E TORNEIOS - FASE 2 (DEMO)    
======================================================================
Equipas inscritas: 6
Jogos realizados:  9
Total de golos no campeonato: 26
Media de golos por jogo:      2.888888888888889
Media de golos (Jornada 1):   3.0
Jogos com goleada (>= 4 g.):  2
----------------------------------------------------------------------
TABELA CLASSIFICATIVA ORDENADA (Validada com Either + HOFs + Folds):
----------------------------------------------------------------------
1º | Sporting CP | J:3 V:2 E:1 D:0 GM:7 GS:3 DG:4 | Pts: 7
2º | SL Benfica | J:3 V:2 E:1 D:0 GM:6 GS:4 DG:2 | Pts: 7
3º | FC Porto | J:3 V:2 E:0 D:1 GM:6 GS:3 DG:3 | Pts: 6
4º | SC Braga | J:3 V:1 E:0 D:2 GM:4 GS:5 DG:-1 | Pts: 3
5º | Vitoria SC | J:3 V:0 E:1 D:2 GM:2 GS:6 DG:-4 | Pts: 1
6º | Gil Vicente FC | J:3 V:0 E:1 D:2 GM:1 GS:5 DG:-4 | Pts: 1
----------------------------------------------------------------------
Equipas invictas: ["Sporting CP","SL Benfica"]
Melhor ataque: Sporting CP (7 golos)
Melhor defesa: Sporting CP (3 golos sofridos)
----------------------------------------------------------------------
EXEMPLOS DE VALIDACAO EXPLICITA (Either ErroDominio):
  Jogo golos negativos -> Left (GolosInvalidos 901)
  Jogo mesma equipa    -> Left (JogoMesmaEquipa 902)
======================================================================
```
