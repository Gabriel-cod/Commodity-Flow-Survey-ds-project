# 10-comum.R
# Tudo que as secoes compartilham: conferencia de pacotes, formatacao de
# numeros, cores e tema dos graficos. Carregado uma vez em relatorio.qmd.

PACOTES <- c("config", "here", "dplyr", "tidyr", "purrr", "tibble", "stringr", "ggplot2", "scales",
             "systemfonts", "ragg", "knitr", "rmarkdown", "broom", "rsample", "yardstick", "marginaleffects")

faltam <- PACOTES[!vapply(PACOTES, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltam) > 0) {
  stop("Faltam pacotes. Rode no R: install.packages(c(",
       paste0('"', faltam, '"', collapse = ", "), "))", call. = FALSE)
}
rm(faltam)

# --- Numeros no padrao brasileiro --------------------------------------------

n_fmt <- function(x, d = 0) {
  format(round(x, d), big.mark = ".", decimal.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE)
}

# "de 40,8% a 106,4%" sem repetir a conta em cada frase.
ic_pct <- function(inf, sup, d = 1) paste0(n_fmt(inf, d), "% a ", n_fmt(sup, d), "%")

# --- Identidade visual -------------------------------------------------------

COR <- c(
  papel = "#F4F1EA",
  marinho = "#0C2340",
  laranja = "#E8641E",
  secundario = "#3E5266",
  rotulo = "#5E6B78",
  linha = "#D8D0C0"
)
COR_SERIE <- c("Sem fator" = "#0C2340", "Com fator" = "#E8641E")

FONTE_PUMS <- "Fonte: CFS 2022 PUMS (Census/BTS)."

registrar_fontes_cfs <- function(pasta = here::here("fontes")) {
  arquivo <- function(estilo) file.path(pasta, paste0("IBMPlexSans-", estilo, ".ttf"))
  systemfonts::register_font("IBM Plex Sans", plain = arquivo("Regular"), bold = arquivo("SemiBold"),
                             italic = arquivo("Italic"), bolditalic = arquivo("SemiBold"))
  options(cfs.fonte_graficos = "IBM Plex Sans")
  invisible("IBM Plex Sans")
}

tema_cfs <- function(base_size = 9, fonte = getOption("cfs.fonte_graficos", "")) {
  ggplot2::theme_minimal(base_size = base_size, base_family = fonte) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = COR[["papel"]], colour = NA),
      text = ggplot2::element_text(colour = COR[["marinho"]]),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.25), margin = ggplot2::margin(b = 4)),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      # margem direita maior: o ultimo rotulo do eixo x nao corta
      plot.margin = ggplot2::margin(10, 24, 10, 4),
      plot.subtitle = ggplot2::element_text(colour = COR[["secundario"]], margin = ggplot2::margin(b = 8)),
      plot.caption = ggplot2::element_text(colour = COR[["rotulo"]], size = ggplot2::rel(0.8), hjust = 0,
                                           margin = ggplot2::margin(t = 8)),
      axis.text = ggplot2::element_text(colour = COR[["secundario"]]),
      axis.title = ggplot2::element_text(colour = COR[["rotulo"]], size = ggplot2::rel(0.9)),
      panel.grid.major = ggplot2::element_line(colour = COR[["linha"]], linewidth = 0.25),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "top",
      legend.justification = "left",
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.key.size = ggplot2::unit(0.8, "lines"),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, colour = COR[["marinho"]])
    )
}

rotulo_num <- function(...) scales::label_number(big.mark = ".", decimal.mark = ",", ...)

# labs() com quebra de linha: titulo e subtitulo longos nao cortam no PDF.
rotulos_cfs <- function(titulo, subtitulo = NULL, rodape = NULL, ..., largura = 80) {
  quebrar <- function(x, n) if (is.null(x)) NULL else stringr::str_wrap(x, n)
  ggplot2::labs(title = quebrar(titulo, largura), subtitle = quebrar(subtitulo, round(largura * 1.15)),
                caption = quebrar(rodape, round(largura * 1.35)), ...)
}

# Duas colunas (linhas, remessas) em formato longo, com a legenda de COR_SERIE.
series_fator <- function(df, sem, com) {
  tidyr::pivot_longer(df, dplyr::all_of(c(sem, com)), names_to = "serie", values_to = "y") |>
    dplyr::mutate(serie = factor(ifelse(serie == .env$sem, "Sem fator", "Com fator"), names(COR_SERIE)))
}
