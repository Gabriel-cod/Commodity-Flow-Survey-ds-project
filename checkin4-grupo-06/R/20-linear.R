# 20-linear.R
# Regressao linear multipla do ln(valor): validacao cruzada, ajuste,
# diagnostico, teste e graficos. Autor: Gustavo.

LARGURA_LADO <- 74


FORMULAS_LIN <- list(
  nulo       = ln_valor ~ 1,
  inicial    = ln_valor ~ ln_peso + modal + setor,
  ampliado   = ln_valor ~ ln_peso + modal + setor + ln_dist + perigosa + temperatura,
  modificado = ln_valor ~ ln_peso + modal + setor + ln_dist + perigosa + temperatura + ln_peso:setor
)

validar_linear <- function(treino, cfg) {
  set.seed(cfg$semente)
  folds <- rsample::vfold_cv(treino, v = cfg$k_folds)

  purrr::imap_dfr(FORMULAS_LIN, function(f, nome) {
    rmse <- purrr::map_dbl(folds$splits, function(s) {
      m <- lm(f, data = rsample::analysis(s))
      fora <- rsample::assessment(s)
      sqrt(mean((fora$ln_valor - predict(m, fora))^2))
    })

    tibble::tibble(
      modelo     = nome,
      rmse_medio = mean(rmse),
      rmse_ep    = sd(rmse) / sqrt(length(rmse))
    )
  })
}

escolher_linear <- function(cv) {
  ordem <- c("nulo", "inicial", "ampliado", "modificado")
  melhor <- cv[which.min(cv$rmse_medio), ]
  aceitos <- cv$modelo[cv$rmse_medio <= melhor$rmse_medio + melhor$rmse_ep]
  ordem[min(which(ordem %in% aceitos))]
}

.diagnostico <- function(m, treino) {
  tibble::tibble(
    ajustado     = fitted(m),
    residuo      = resid(m),
    padronizado  = rstandard(m),
    studentizado = rstudent(m),
    alavancagem  = hatvalues(m),
    cook         = cooks.distance(m),
    ln_peso      = treino$ln_peso,
    setor        = treino$setor
  )
}

.resumo_diagnostico <- function(m) {
  n  <- stats::nobs(m)
  p1 <- length(coef(m))
  r  <- resid(m)
  tibble::tibble(
    n                 = n,
    alavancagem_media = p1 / n,
    studentizado_3    = sum(abs(rstudent(m)) > 3),
    alavancagem_3x    = sum(hatvalues(m) > 3 * p1 / n),
    alavancagem_max   = max(hatvalues(m)),
    cook_4n           = sum(cooks.distance(m) > 4 / n),
    cook_max          = max(cooks.distance(m)),
    assimetria        = mean(r^3) / mean(r^2)^1.5,
    curtose           = mean(r^4) / mean(r^2)^2
  )
}

# As remessas com maior distancia de Cook: as que mais mudam o ajuste.
.mais_influentes <- function(m, treino, n = 5) {
  cook <- cooks.distance(m)
  i <- order(cook, decreasing = TRUE)[seq_len(n)]
  tibble::tibble(
    setor = as.character(treino$setor[i]), modal = as.character(treino$modal[i]),
    peso = exp(treino$ln_peso[i]), valor = exp(treino$ln_valor[i]), previsto = exp(fitted(m)[i]),
    studentizado = rstudent(m)[i], cook = cook[i])
}

# Eixos com virgula decimal.
eixos_num <- function() {
  list(ggplot2::scale_x_continuous(labels = rotulo_num()), ggplot2::scale_y_continuous(labels = rotulo_num()))
}

.grafico_qq <- function(r, rodape) {
  p <- stats::ppoints(2000)
  d <- tibble::tibble(teorico = stats::qnorm(p), amostral = stats::quantile(r, p, names = FALSE))
  ggplot2::ggplot(d, ggplot2::aes(teorico, amostral)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, colour = COR[["laranja"]], linewidth = 0.6) +
    ggplot2::geom_point(colour = COR[["marinho"]], size = 0.7, shape = 16) +
    rotulos_cfs("QQ normal dos resíduos padronizados",
                "Pontos sobre a reta laranja = resíduos normais. Pontas que se afastam = caudas mais pesadas que a normal.",
                rodape, x = "Quantil da normal", y = "Quantil dos resíduos", largura = LARGURA_LADO) +
    eixos_num() + tema_cfs()
}

gvif <- function(modelo) {
  x <- model.matrix(modelo)[, -1, drop = FALSE]
  atrib <- attr(model.matrix(modelo), "assign")[-1]
  r <- cor(x)
  det_r <- det(r)
  termos <- attr(terms(modelo), "term.labels")
  purrr::map_dfr(seq_along(termos), function(i) {
    j <- atrib == i
    valor <- det(r[j, j, drop = FALSE]) * det(r[!j, !j, drop = FALSE]) / det_r
    tibble::tibble(preditor = termos[i], gl = sum(j), gvif = valor,
                   gvif_ajustado = valor^(1 / (2 * sum(j))))
  })
}

rotular_termo <- function(termo) {
  r <- termo
  r <- sub("^\\(Intercept\\)$", "Intercepto", r)
  r <- gsub("ln_peso", "ln(peso)", r)
  r <- gsub("ln_dist", "ln(distância)", r)
  r <- gsub("ln_valor", "ln(valor)", r)
  r <- sub("^modal(.+)$", "Modal: \\1", r)
  r <- sub("^setor(.+)$", "Setor: \\1", r)
  r <- sub(":setor$", " × setor", r)
  r <- sub(":setor", " × setor: ", r)
  r <- sub("^modal$", "Modal", r)
  r <- sub("^setor$", "Setor", r)
  r <- sub("^perigosa$", "Carga perigosa", r)
  r <- sub("^temperatura$", "Temperatura controlada", r)
  r <- sub("^perigosaSim$", "Perigosa: sim", r)
  r <- sub("^temperaturaSim$", "Temperatura controlada: sim", r)
  r
}

medias_faixa <- function(d, x, y) {
  d |>
    dplyr::mutate(faixa = dplyr::ntile(.data[[x]], 20)) |>
    dplyr::group_by(faixa) |>
    dplyr::summarise(x = mean(.data[[x]]), y = mean(.data[[y]]), .groups = "drop")
}

calcular_linear <- function(dados, cfg) {
  cv <- validar_linear(dados$treino, cfg)
  escolhido <- escolher_linear(cv)

  m <- lm(FORMULAS_LIN[[escolhido]], data = dados$treino)

  coeficientes <- broom::tidy(m, conf.int = TRUE) |>
    dplyr::mutate(
      rotulo  = rotular_termo(term),
      pct     = 100 * (exp(estimate) - 1),
      pct_inf = 100 * (exp(conf.low) - 1),
      pct_sup = 100 * (exp(conf.high) - 1)
    )

  ajuste <- broom::glance(m) |>
    dplyr::transmute(
      n           = nrow(dados$treino),
      r2          = r.squared,
      r2_ajustado = adj.r.squared,
      rse         = sigma
    )

  m <- marginaleffects::set_modeldata(m, dados$treino)
  efeito_peso <- marginaleffects::avg_comparisons(
    m,
    variables = list(ln_peso = log(2)),
    by = "setor"
  ) |>
    tibble::as_tibble() |>
    dplyr::transmute(
      setor,
      pct     = 100 * (exp(estimate) - 1),
      pct_inf = 100 * (exp(conf.low) - 1),
      pct_sup = 100 * (exp(conf.high) - 1)
    )

  diagnostico <- .diagnostico(m, dados$treino)
  diagnostico_resumo <- .resumo_diagnostico(m)
  gvif_res <- gvif(m)
  influentes <- .mais_influentes(m, dados$treino)

  # avaliacao-final: único lugar em que o teste é usado
  residuo <- dados$teste$ln_valor - predict(m, dados$teste)
  rmse_teste <- sqrt(mean(residuo^2))
  rmse_nulo <- sqrt(mean((dados$teste$ln_valor - mean(dados$treino$ln_valor))^2))
  teste <- tibble::tibble(
    rmse_teste = rmse_teste,
    rmse_nulo  = rmse_nulo,
    fator      = exp(rmse_teste),
    fator_nulo = exp(rmse_nulo),
    pct_dentro = 100 * mean(abs(residuo) <= rmse_teste)
  )

  list(
    cv                 = cv,
    escolhido          = escolhido,
    coeficientes       = coeficientes,
    efeito_peso        = efeito_peso,
    ajuste             = ajuste,
    teste              = teste,
    diagnostico        = diagnostico,
    diagnostico_resumo = diagnostico_resumo,
    gvif               = gvif_res,
    influentes         = influentes
  )
}



graficos_linear <- function(lin, rodape = "Fonte: CFS 2022 PUMS (amostra de treino).") {
  d <- lin$diagnostico
  resumo <- lin$diagnostico_resumo

  rotulos_lado <- function(titulo, sub, ...) {
    rotulos_cfs(titulo, sub, rodape, ..., largura = LARGURA_LADO)
  }

  pontos <- function(...) {
    ggplot2::geom_point(alpha = 0.05, size = 0.5, colour = COR[["marinho"]], shape = 16, ...)
  }

  faixas <- function(dados, x, y) {
    m <- medias_faixa(dados, x, y)
    list(
      ggplot2::geom_line(data = m, ggplot2::aes(x, y), colour = COR[["laranja"]], linewidth = 0.7),
      ggplot2::geom_point(data = m, ggplot2::aes(x, y), colour = COR[["laranja"]], size = 1.1)
    )
  }

  peso_setor <- ggplot2::ggplot(
    lin$efeito_peso,
    ggplot2::aes(x = pct, y = stats::reorder(setor, pct))
  ) +
    ggplot2::geom_vline(xintercept = 0, colour = COR[["secundario"]], linetype = "22", linewidth = 0.4) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = pct_inf, xmax = pct_sup), orientation = "y", width = 0.2, colour = COR[["marinho"]]) +
    ggplot2::geom_point(size = 2.5, colour = COR[["laranja"]]) +
    rotulos_cfs(
      "O dobro do peso acompanha valor maior em todos os setores",
      "Mantidos modal, distância, carga perigosa e temperatura controlada (IC 95%).",
      rodape,
      x = "Diferença no valor típico entre remessas com o dobro do peso (%)",
      y = NULL
    ) +
    tema_cfs()

  residuos <- ggplot2::ggplot(d, ggplot2::aes(ajustado, residuo)) +
    pontos() +
    ggplot2::geom_hline(yintercept = 0, colour = COR[["secundario"]], linewidth = 0.4) +
    faixas(d, "ajustado", "residuo") +
    rotulos_lado(
      "Resíduos × valores ajustados",
      "Laranja: média dos resíduos em 20 faixas de igual contagem.",
      x = "ln(valor) ajustado",
      y = "Resíduo"
    ) +
    eixos_num() + tema_cfs()

  escala_locacao <- ggplot2::ggplot(d, ggplot2::aes(ajustado, sqrt(abs(padronizado)))) +
    pontos() +
    faixas(dplyr::mutate(d, raiz = sqrt(abs(padronizado))), "ajustado", "raiz") +
    rotulos_lado(
      "Escala-locação",
      "Raiz do |resíduo padronizado|. Linha laranja inclinada = variância variável.",
      x = "ln(valor) ajustado",
      y = "√|resíduo padronizado|"
    ) +
    eixos_num() + tema_cfs()

  qq <- .grafico_qq(d$padronizado, rodape)

  alavancagem <- ggplot2::ggplot(d, ggplot2::aes(alavancagem, studentizado)) +
    ggplot2::geom_point(ggplot2::aes(colour = cook > 4 / resumo$n), alpha = 0.25, size = 0.6, shape = 16) +
    ggplot2::scale_colour_manual(
      values = c(`FALSE` = COR[["rotulo"]], `TRUE` = COR[["laranja"]]),
      labels = c("Cook ≤ 4/n", "Cook > 4/n"),
      name = NULL
    ) +
    ggplot2::geom_hline(yintercept = c(-3, 3), colour = COR[["secundario"]], linetype = "22", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = 3 * resumo$alavancagem_media, colour = COR[["secundario"]], linetype = "22", linewidth = 0.4) +
    rotulos_lado(
      "Alavancagem × resíduo studentizado",
      sprintf(
        "Tracejados: |studentizado| = 3 e 3·(p+1)/n = %s. Cook máx. = %s.",
        n_fmt(3 * resumo$alavancagem_media, 5),
        n_fmt(resumo$cook_max, 4)
      ),
      x = "Alavancagem (hat)",
      y = "Resíduo studentizado"
    ) +
    eixos_num() + tema_cfs() +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(alpha = 1, size = 2)))

  list(
    peso_setor     = peso_setor,
    residuos       = residuos,
    escala_locacao = escala_locacao,
    qq             = qq,
    alavancagem    = alavancagem
  )
}
