
1. **Arquivos entregues:** `R/20-linear.R`, `secoes/05a-linear.qmd`, `secoes/apC-linear.qmd` e este `notas-gustavo.md`.
2. **Funções esperadas em `R/20-linear.R`:** `validar_linear()`, `escolher_linear()`, `calcular_linear(dados, cfg)` e `graficos_linear(lin)`. O `source()` do script não executa código solto.
3. **Avaliação no teste:** `dados$teste` é usado uma única vez dentro do bloco `# avaliacao-final` em `calcular_linear()`.
4. **Dependências do kit comum:** os `.qmd` e `graficos_linear()` usam `lin`, `cfg`, `n_fmt()`, `COR`, `tema_cfs()` e `rotulos_cfs()` do `R/10-comum.R` (não há `library()`, `setwd()` nem caminhos absolutos nos arquivos).
5. **Limpeza antes de integrar:** se houver blocos `if (!exists(...))` de teste local no topo do `lin-setup` de `secoes/05a-linear.qmd`, podem ser removidos antes do render final do relatório principal.