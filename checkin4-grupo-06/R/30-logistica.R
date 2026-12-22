# 30-logistica.R
# Regressao logistica de "vai de caminhao": validacao cruzada, limiar por
# custo, teste, tabelas e graficos. Autora: Mirella.

FORMULAS_LOG <- list(
  simples  = caminhao ~ ln_peso,
  multipla = caminhao ~ ln_peso + ln_dist + ln_valor + setor + perigosa + temperatura
)
EM_LOG <- c("ln_peso", "ln_dist", "ln_valor")

.rotulo_termo <- function(term) {
  dplyr::case_when(
    term == "ln_peso"        ~ "Peso dobrado",
    term == "ln_dist"        ~ "Distância dobrada",
    term == "ln_valor"       ~ "Valor dobrado",
    term == "perigosaSim"    ~ "Carga perigosa",
    term == "temperaturaSim" ~ "Temperatura controlada",
    startsWith(term, "setor") ~ paste0("Setor: ", sub("^setor", "", term)),
    TRUE ~ term
  )
}

.calcular_perfis <- function(m, treino) {
  novos <- tibble::tribble(
    ~perfil, ~variante, ~peso_lb, ~dist_km, ~valor_usd, ~setor, ~perigosa, ~temperatura,
    "Atacado",   "sem temperatura", 2000, 100, 3000, "Comércio atacadista",         "Não", "Não",
    "Atacado",   "com temperatura", 2000, 100, 3000, "Comércio atacadista",         "Não", "Sim",
    "Indústria", "500 lb",           500, 300, 2000, "Indústria de transformação",  "Não", "Não",
    "Indústria", "1.000 lb",        1000, 300, 2000, "Indústria de transformação",  "Não", "Não"
  ) |>
    dplyr::mutate(
      ln_peso = log(peso_lb), ln_dist = log(dist_km), ln_valor = log(valor_usd),
      setor = factor(setor, levels(treino$setor)),
      perigosa = factor(perigosa, c("Não", "Sim")),
      temperatura = factor(temperatura, c("Não", "Sim"))
    )
  m <- marginaleffects::set_modeldata(m, treino)
  pr <- marginaleffects::predictions(m, newdata = novos)
  novos |>
    dplyr::mutate(prob = pr$estimate, prob_inf = pr$conf.low, prob_sup = pr$conf.high) |>
    dplyr::select(perfil, variante, prob, prob_inf, prob_sup,
                  peso_lb, dist_km, valor_usd)
}


GRADE_LIMIAR <- seq(0.05, 0.95, by = 0.01)

previsoes_fora <- function(treino, cfg) {
  set.seed(cfg$semente)
  folds <- rsample::vfold_cv(treino, v = cfg$k_folds, strata = caminhao)
  purrr::map_dfr(folds$splits, function(s) {
    fora <- rsample::assessment(s)
    purrr::imap_dfr(FORMULAS_LOG, function(f, nome) {
      m_k <- glm(f, family = binomial(), data = rsample::analysis(s))
      tibble::tibble(modelo = nome, caminhao = fora$caminhao,
                     prob = unname(predict(m_k, fora, type = "response")))
    })
  })
}

custo_limiares <- function(oof, custo_fn, custo_fp, grade = GRADE_LIMIAR) {
  purrr::map_dfr(grade, function(l) {
    sim <- oof$prob >= l
    fn <- sum(!sim & oof$caminhao == "Sim")
    fp <- sum(sim & oof$caminhao == "Não")
    tibble::tibble(limiar = l, fn = fn, fp = fp,
                   custo_por_mil = 1000 * (custo_fn * fn + custo_fp * fp) / nrow(oof))
  })
}

.escolhe_limiar <- function(curva) curva$limiar[which.min(curva$custo_por_mil)]

.calcular_rc <- function(m) {
  broom::tidy(m, conf.int = TRUE, exponentiate = TRUE) |>
    dplyr::filter(term != "(Intercept)") |>
    dplyr::mutate(
      pot    = ifelse(term %in% EM_LOG, log(2), 1),
      rc     = estimate^pot,
      rc_inf = conf.low^pot,
      rc_sup = conf.high^pot,
      rotulo = .rotulo_termo(term)
    ) |>
    dplyr::select(term, rotulo, rc, rc_inf, rc_sup, p_valor = p.value)
}


avaliacao_final <- function(m, dados, limiar, cfg) {
  # avaliacao-final: unico lugar em que o teste e usado
  prev <- tibble::tibble(
    caminhao = dados$teste$caminhao,
    prob     = unname(predict(m, dados$teste, type = "response")),
    classe   = factor(ifelse(prob >= limiar, "Sim", "Não"), levels = c("Não", "Sim"))
  )
  met <- yardstick::metric_set(yardstick::sens, yardstick::spec,
                               yardstick::precision, yardstick::accuracy)(
    prev, truth = caminhao, estimate = classe, event_level = "second")
  met <- stats::setNames(met$.estimate, met$.metric)
  auc <- yardstick::roc_auc(prev, caminhao, prob, event_level = "second")$.estimate

  vp <- sum(prev$classe == "Sim" & prev$caminhao == "Sim")
  fp <- sum(prev$classe == "Sim" & prev$caminhao == "Não")
  fn <- sum(prev$classe == "Não" & prev$caminhao == "Sim")
  vn <- sum(prev$classe == "Não" & prev$caminhao == "Não")
  n  <- nrow(prev)
  classe_maj <- names(which.max(table(dados$treino$caminhao)))

  list(
    teste = tibble::tibble(
      vp = vp, fp = fp, fn = fn, vn = vn,
      sens = met[["sens"]], spec = met[["spec"]],
      precision = met[["precision"]], accuracy = met[["accuracy"]], auc = auc,
      acuracia_regua = mean(prev$caminhao == classe_maj),
      custo_modelo   = 1000 * (cfg$custo_fn * fn + cfg$custo_fp * fp) / n,
      custo_todas    = 1000 * cfg$custo_fp * sum(prev$caminhao == "Não") / n,
      custo_nenhuma  = 1000 * cfg$custo_fn * sum(prev$caminhao == "Sim") / n
    ),
    roc = yardstick::roc_curve(prev, caminhao, prob, event_level = "second") |>
      dplyr::mutate(conjunto = "Teste")
  )
}

calcular_logistica <- function(dados, cfg) {
  treino <- dados$treino
  m      <- glm(FORMULAS_LOG$multipla, family = binomial(), data = treino)
  rc     <- .calcular_rc(m)
  perfis <- .calcular_perfis(m, treino)

  oof    <- previsoes_fora(treino, cfg)
  cv_auc <- oof |> dplyr::group_by(modelo) |>
    yardstick::roc_auc(caminhao, prob, event_level = "second") |>
    dplyr::ungroup() |>
    dplyr::transmute(modelo, auc = .estimate)
  oof_m  <- dplyr::filter(oof, modelo == "multipla")
  curva  <- custo_limiares(oof_m, cfg$custo_fn, cfg$custo_fp)
  limiar <- curva$limiar[which.min(curva$custo_por_mil)]

  n_sim <- sum(oof_m$caminhao == "Sim"); n_nao <- nrow(oof_m) - n_sim
  metricas_limiar <- dplyr::transmute(
    curva, limiar,
    sens     = (n_sim - fn) / n_sim,
    spec     = (n_nao - fp) / n_nao,
    precisao = (n_sim - fn) / (n_sim - fn + fp))

  sensibilidade_custo <- purrr::map_dfr(cfg$razoes_custo, function(r) {
    c_r <- custo_limiares(oof_m, custo_fn = r, custo_fp = cfg$custo_fp)
    l   <- c_r$limiar[which.min(c_r$custo_por_mil)]
    cl  <- factor(ifelse(oof_m$prob >= l, "Sim", "Não"), levels = c("Não", "Sim"))
    tibble::tibble(
      razao = r, limiar = l,
      sens = yardstick::sens_vec(oof_m$caminhao, cl, event_level = "second"),
      spec = yardstick::spec_vec(oof_m$caminhao, cl, event_level = "second"))
  })

  fim <- avaliacao_final(m, dados, limiar, cfg)
  roc_treino <- yardstick::roc_curve(oof_m, caminhao, prob, event_level = "second") |>
    dplyr::mutate(conjunto = "Treino (validação cruzada)")

  list(
    rc = rc, perfis = perfis, cv_auc = cv_auc,
    curva_custo = curva, limiar = limiar,
    sensibilidade_custo = sensibilidade_custo,
    teste = fim$teste,
    roc = dplyr::bind_rows(roc_treino, fim$roc),
    coef = broom::tidy(m),
    gvif = gvif(m),
    influencia = tibble::tibble(
      n = stats::nobs(m),
      studentizado_3 = sum(abs(stats::rstudent(m)) > 3),
      alavancagem_3x = sum(stats::hatvalues(m) > 3 * length(stats::coef(m)) / stats::nobs(m)),
      cook_4n = sum(stats::cooks.distance(m) > 4 / stats::nobs(m)),
      cook_max = max(stats::cooks.distance(m))),
    metricas_limiar = metricas_limiar,
    composicao_nao = treino |> dplyr::filter(caminhao == "Não") |>
      dplyr::count(modal, name = "n") |>
      dplyr::mutate(prop = n / sum(n)) |> dplyr::arrange(dplyr::desc(n))
  )
}

graficos_logistica <- function(logi, rodape = "Fonte: CFS 2022 PUMS (amostra de treino).") {
  lim <- logi$limiar
  linha_limiar <- ggplot2::geom_vline(xintercept = lim, linetype = "22", colour = COR[["laranja"]], linewidth = 0.6)
  eixo_prop <- ggplot2::scale_y_continuous(labels = scales::label_percent(decimal.mark = ","))
  eixo_limiar <- ggplot2::scale_x_continuous(labels = scales::label_number(decimal.mark = ",", accuracy = 0.01))

  custo <- ggplot2::ggplot(logi$curva_custo, ggplot2::aes(limiar, custo_por_mil)) +
    ggplot2::geom_line(colour = COR[["marinho"]], linewidth = 0.8) + linha_limiar + eixo_limiar +
    rotulos_cfs(paste0("O menor custo fica com o limiar de ", .num(lim, 2)),
                "Previsões de validação cruzada. Tracejado: limiar escolhido.", rodape,
                x = "Limiar de probabilidade", y = "Custo dos erros por mil remessas") +
    tema_cfs()

  roc <- ggplot2::ggplot(logi$roc, ggplot2::aes(1 - specificity, sensitivity, colour = conjunto)) +
    ggplot2::geom_abline(linetype = "dotted", colour = COR[["rotulo"]]) +
    ggplot2::geom_path(linewidth = 0.7) + eixo_prop +
    ggplot2::scale_x_continuous(labels = scales::label_percent(decimal.mark = ",")) +
    ggplot2::scale_colour_manual(values = c("Teste" = COR[["laranja"]],
                                            "Treino (validação cruzada)" = COR[["marinho"]])) +
    rotulos_cfs("A curva ROC do teste acompanha a do treino", NULL,
                "Fonte: CFS 2022 PUMS (amostras de treino e de teste).",
                x = "1 - especificidade", y = "Sensibilidade", colour = NULL) +
    tema_cfs()

  metricas_limiar <- logi$metricas_limiar |>
    dplyr::rename("Sensibilidade" = sens, "Especificidade" = spec, "Precisão" = precisao) |>
    tidyr::pivot_longer(-limiar, names_to = "medida", values_to = "valor") |>
    ggplot2::ggplot(ggplot2::aes(limiar, valor, colour = medida, linetype = medida)) +
    ggplot2::geom_line(linewidth = 0.8) + linha_limiar + eixo_prop + eixo_limiar +
    ggplot2::scale_colour_manual(values = c("Sensibilidade" = COR[["marinho"]],
                                            "Especificidade" = COR[["laranja"]], "Precisão" = COR[["rotulo"]])) +
    ggplot2::scale_linetype_manual(values = c("Sensibilidade" = "solid", "Especificidade" = "solid",
                                              "Precisão" = "42")) +
    rotulos_cfs("Quanto maior o limiar, menos caminhões o modelo reconhece",
                "Tracejado vertical: limiar escolhido.", rodape,
                x = "Limiar de probabilidade", y = "Proporção", colour = NULL, linetype = NULL) +
    tema_cfs()

  list(custo = custo, roc = roc, metricas_limiar = metricas_limiar)
}

# ---- Ajudantes de formatacao e tabelas ----

.pct <- function(x, d = 0) {
  paste0(format(round(100 * x, d), decimal.mark = ",", nsmall = d, trim = TRUE), "%")
}
.num <- function(x, d = 2) {
  format(round(x, d), decimal.mark = ",", nsmall = d, trim = TRUE)
}
.mil <- function(x) {
  format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
}

tabela_rc_cliente <- function(logi) {
  f <- function(x) ifelse(x < 0.1, .num(x, 3), .num(x, 2))
  tibble::tibble(
    `Característica`   = logi$rc$rotulo,
    `Razão de chances` = f(logi$rc$rc),
    `IC 95%`           = paste0(f(logi$rc$rc_inf), " a ", f(logi$rc$rc_sup))
  )
}

tabela_perfis_cliente <- function(logi) {
  p <- logi$perfis
  tibble::tibble(
    Perfil                      = p$perfil,
    Variante                    = p$variante,
    `Probabilidade de caminhão` = .pct(p$prob, 1),
    `IC 95%`                    = paste0(.pct(p$prob_inf, 1), " a ", .pct(p$prob_sup, 1))
  )
}

tabela_sensib_cliente <- function(logi) {
  s <- logi$sensibilidade_custo
  tibble::tibble(
    `Custo de deixar passar um caminhão` = paste0(s$razao, " para 1"),
    `Limiar escolhido`                   = .num(s$limiar, 2),
    `Sensibilidade`                      = .pct(s$sens, 1),
    `Especificidade`                     = .pct(s$spec, 1)
  )
}

matriz_confusao_cliente <- function(logi) {
  t <- logi$teste
  matrix(
    c(t$vp, t$fn, t$fp, t$vn), nrow = 2, byrow = TRUE,
    dimnames = list(
      c("Foi de caminhão", "Não foi de caminhão"),
      c("Modelo aponta caminhão", "Modelo não aponta caminhão")
    )
  )
}

tabela_teste_cliente <- function(logi) {
  t <- logi$teste
  tibble::tibble(
    Medida = c("Sensibilidade", "Especificidade", "Precisão", "Acurácia do modelo",
               "Acurácia de quem chuta sempre a classe mais comum (régua)", "AUC",
               "Custo por mil remessas: com o modelo",
               "Custo por mil remessas: caminhão para todas",
               "Custo por mil remessas: caminhão para nenhuma"),
    Valor  = c(.pct(t$sens, 1), .pct(t$spec, 1), .pct(t$precision, 1), .pct(t$accuracy, 1),
               .pct(t$acuracia_regua, 1), .num(t$auc, 3),
               .mil(t$custo_modelo), .mil(t$custo_todas), .mil(t$custo_nenhuma))
  )
}

# ---- Apendice C ----
tabela_coef_apendice <- function(logi) {
  c <- logi$coef
  tibble::tibble(
    Termo         = rotular_termo(c$term),
    `Coeficiente` = .num(c$estimate, 3),
    `Erro padrão` = .num(c$std.error, 3),
    `z`           = .num(c$statistic, 1),
    `p`           = ifelse(c$p.value < 0.001, "< 0,001", .num(c$p.value, 3))
  )
}

tabela_cvauc_apendice <- function(logi) {
  tibble::tibble(
    Modelo = ifelse(logi$cv_auc$modelo == "multipla", "Múltiplo", "Simples (só peso)"),
    `AUC na validação cruzada` = .num(logi$cv_auc$auc, 3)
  )
}

tabela_modal_apendice <- function(logi) {
  tibble::tibble(
    Modal = logi$composicao_nao$modal,
    `Remessas (treino)` = .mil(logi$composicao_nao$n),
    `Participação`      = .pct(logi$composicao_nao$prop, 1)
  )
}
