# 01-gerar-base.R
# Gera os dois arquivos que o relatorio le:
#   dados/processados/base_modelagem.rds  treino, teste e tabela de fluxo
#   dados/processados/agregados_eda.rds   resumos da secao 4, com e sem fator
# Uso, na raiz do projeto, depois de R/00-baixar-dados.R:
#   Rscript R/01-gerar-base.R
# Aqui cfg() e funcao (R/preparo/config.R); no relatorio, cfg e uma lista.
# Por isso este script roda na propria sessao, nunca dentro do relatorio.

suppressPackageStartupMessages({
  library(dplyr)
  library(dbplyr)
})
for (arquivo in c("config.R", "banco.R", "modelagem.R", "02_trata_base.R", "base_modelagem.R")) {
  source(here::here("R", "preparo", arquivo))
}

# Faixas de peso da secao 4, em libras. O ultimo limite separa as remessas
# acima da carga usual de um caminhao.
LIMITES_PESO <- c(10, 50, 150, 500, 1000, 5000, 10000, 50000)

# Fluxo: cada passo na ordem em que o codigo filtra a base.
calcular_fluxo <- function(base, bm) {
  con <- dbplyr::remote_con(base)
  n <- DBI::dbGetQuery(con, "
    SELECT count(*) AS total,
           count(*) FILTER (WHERE fl_sctg_colapsado) AS sctg,
           count(*) FILTER (WHERE NOT fl_sctg_colapsado AND MODE = '30') AS modal
    FROM cfs_tratada")
  n <- lapply(n, as.numeric)
  populacao <- n$total - n$sctg - n$modal
  stopifnot(populacao == bm$populacao$linhas)
  tibble::tribble(
    ~etapa, ~fora, ~restam,
    "Arquivo do Census", 0, n$total,
    "Mercadoria agrupada pelo Census", n$sctg, n$total - n$sctg,
    "Meio de transporte desconhecido", n$modal, populacao,
    "Valor, peso ou distância ausente", bm$populacao$ausentes, populacao - bm$populacao$ausentes,
    "Sorteio da amostra", populacao - nrow(bm$treino) - nrow(bm$teste), nrow(bm$treino) + nrow(bm$teste)
  )
}

# Resumos da populacao de modelagem. "linhas" conta cada remessa do arquivo uma
# vez; "remessas" soma o WGT_FACTOR e estima as remessas dos EUA. O fator nunca
# multiplica peso, valor nem distancia.
calcular_agregados <- function(base) {
  con <- dbplyr::remote_con(base)
  faixa <- paste("CASE", paste(sprintf("WHEN ln_peso <= ln(%d) + 1e-9 THEN %d",
    as.integer(LIMITES_PESO), seq_along(LIMITES_PESO)), collapse = " "),
    "ELSE", length(LIMITES_PESO) + 1, "END")
  DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP VIEW eda AS SELECT *, %s AS faixa FROM (%s)",
                              faixa, sql_modelagem(base)))
  contar <- function(por) {
    DBI::dbGetQuery(con, sprintf("
      SELECT %s, count(*)::DOUBLE AS linhas, sum(WGT_FACTOR) AS remessas,
             (count(*) FILTER (WHERE caminhao = 'Sim'))::DOUBLE AS linhas_caminhao,
             coalesce(sum(WGT_FACTOR) FILTER (WHERE caminhao = 'Sim'), 0) AS remessas_caminhao
      FROM eda GROUP BY %s ORDER BY %s", por, por, por))
  }
  # Mediana do valor por faixa: a menor em que o acumulado passa da metade.
  mediana <- function(peso) {
    DBI::dbGetQuery(con, sprintf("
      WITH v AS (SELECT faixa, ln_valor, sum(%s)::DOUBLE AS n FROM eda GROUP BY ALL),
           a AS (SELECT faixa, ln_valor, sum(n) OVER (PARTITION BY faixa ORDER BY ln_valor) AS ac,
                        sum(n) OVER (PARTITION BY faixa) AS total FROM v)
      SELECT faixa, exp(min(ln_valor)) AS mediana FROM a WHERE ac >= total / 2
      GROUP BY faixa ORDER BY faixa", peso))
  }
  valor <- merge(setNames(mediana("1"), c("faixa", "sem_fator")),
                 setNames(mediana("WGT_FACTOR"), c("faixa", "com_fator")))
  setores <- contar("setor")
  setores$setor <- unname(SETORES[setores$setor])
  list(limites_peso = LIMITES_PESO, peso = contar("faixa"), valor = valor,
       modal = contar("modal"), setor = setores)
}

base <- obter_base_tratada()
bm <- calcular_base_modelagem(base)
fluxo <- calcular_fluxo(base, bm)
agregados <- calcular_agregados(base)
fechar_base(base)

pasta <- here::here("dados", "processados")
dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
saveRDS(list(treino = bm$treino, teste = bm$teste, fluxo = fluxo, populacao = bm$populacao,
             preditores = bm$preditores), file.path(pasta, "base_modelagem.rds"))
saveRDS(agregados, file.path(pasta, "agregados_eda.rds"))
message("Pronto: ", nrow(bm$treino), " remessas de treino e ", nrow(bm$teste), " de teste.")
