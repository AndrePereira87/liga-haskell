# Sistema de Gestão de Liga Desportiva e Torneios em Haskell

Projeto semestral desenvolvido no âmbito da unidade curricular de **Programação Funcional**.

## Identificação da Equipa
- **André Tomás Pereira** (`al81393@alunos.utad.pt`)
- **Rodrigo Pereira Alves** (`pocas.alves@gmail.com`)
- **Hugo Daniel Sousa Lázaro**

---

## 1. Objetivo e Descrição do Projeto
O projeto consiste na conceção e implementação de um sistema funcional puro para gerir uma **Liga Desportiva / Torneio**, permitindo representar equipas, jornadas e jogos disputados, bem como calcular estatísticas desportivas e gerar automaticamente a **tabela classificativa ordenada** segundo os critérios regulamentares oficiais.

A arquitetura segue o princípio **Functional Core / Imperative Shell**, isolando todas as regras de negócio, cálculos e algoritmos recursivos em módulos puros (`Model` e `Domain`) e reservando os efeitos secundários (`IO`) exclusivamente para a demonstração e execução de testes (`Main` e `TestMain`).

---

## 2. Estrutura do Projeto (Fase 1)

```text
liga-haskell/
├── app/
│   └── Main.hs              # Ponto de entrada e demonstração da tabela classificativa
├── src/
│   ├── Model.hs             # Tipos algébricos (data, type, record syntax) e estado inicial
│   └── Domain.hs            # Funções puras de domínio e algoritmos recursivos
├── test/
│   └── TestMain.hs          # Dados de teste estáticos e bateria de asserções unitárias
├── cabal.project
├── liga-haskell.cabal
└── README.md
```

---

## 3. Conceitos de Programação Funcional Aplicados (Fase 1)

1. **Sinónimos de Tipo (`type`)**: `Id`, `Nome`, `Cidade`, `Golos`, `Pontos`, `Jornada` para expressividade semântica nas assinaturas de tipos.
2. **Tipos Algébricos Soma (`data`)**: `Resultado` (`VitoriaCasa | VitoriaFora | Empate`) e `Divisao` (`PrimeiraLiga | SegundaLiga`) com derivação de `Show` e `Eq`.
3. **Registos (`record syntax`)**: `Equipa`, `Jogo` e `LinhaTabela` com funções de acesso geradas automaticamente e atualização imutável.
4. **Funções Puras com *Guards* e *Pattern Matching***:
   - `resultadoJogo`: determinação do desfecho por *guards* (`|`).
   - `pontosObtidosCasa` / `pontosObtidosFora`: atribuição de pontos por *pattern matching* (`case ... of`).
   - `melhorClassificada`: regras de desempate em cascata (1.º Pontos $\rightarrow$ 2.º Diferença de Golos $\rightarrow$ 3.º Golos Marcados).
5. **Recursão Estrutural sobre Listas**:
   - `existeEquipaRec` e `procurarEquipaRec` (com retorno seguro em `Maybe Equipa`).
   - `jogosDaEquipaRec`, `jogosDaJornadaRec`, `contarVitoriasRec` e `equipasInvictasRec`.
   - `inserirOrdenadoRec` e `ordenarTabelaRec` (**Insertion Sort recursivo** da tabela classificativa).
   - `aplicarJogoNaTabelaRec`, `inicializarTabelaRec` e `processarJogosRec`.
6. **Recursão de Cauda com Acumulador (*Tail Recursion*)**:
   - `totalGolosLigaRec`: soma acumulada de todos os golos do campeonato.

---

## 4. Instruções de Compilação e Execução

### Executar a Demonstração (sem gerar binários intermédios)
Na raiz do projeto (`liga-haskell/`):
```powershell
runghc -Wall -isrc app/Main.hs
```

### Executar a Bateria de Testes Unitários
```powershell
runghc -Wall -isrc test/TestMain.hs
```

### Compilar e Executar com GHC
```powershell
ghc -Wall -isrc app/Main.hs -o liga-demo.exe
.\liga-demo.exe
```

### Executar via Cabal
```powershell
cabal run liga-haskell
cabal test
```

---

## 5. Exemplo de Saída (Fase 1)

```text
======================================================================
   SISTEMA DE GESTAO DE LIGA DESPORTIVA E TORNEIOS - FASE 1 (DEMO)    
======================================================================
Equipas inscritas: 6
Jogos realizados:  9
Total de golos no campeonato: 26
----------------------------------------------------------------------
TABELA CLASSIFICATIVA ORDENADA (Calculada e Ordenada Recursivamente):
----------------------------------------------------------------------
1º | Sporting CP | J:3 V:2 E:1 D:0 GM:7 GS:3 DG:4 | Pts: 7
2º | SL Benfica | J:3 V:2 E:1 D:0 GM:6 GS:4 DG:2 | Pts: 7
3º | FC Porto | J:3 V:2 E:0 D:1 GM:6 GS:3 DG:3 | Pts: 6
4º | SC Braga | J:3 V:1 E:0 D:2 GM:4 GS:5 DG:-1 | Pts: 3
5º | Vitoria SC | J:3 V:0 E:1 D:2 GM:2 GS:6 DG:-4 | Pts: 1
6º | Gil Vicente FC | J:3 V:0 E:1 D:2 GM:1 GS:5 DG:-4 | Pts: 1
======================================================================
```
