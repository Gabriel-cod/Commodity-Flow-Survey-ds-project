# 00-baixar-dados.R
# Baixa o CFS 2022 PUMS do site do Census e confere o arquivo pelo MD5.
# So e necessario para refazer dados/processados/ (2,8 GB em disco).
# Uso, na raiz do projeto:  Rscript R/00-baixar-dados.R

fonte <- config::get("fonte", file = here::here("config.yml"))
csv <- here::here(config::get("caminhos", file = here::here("config.yml"))$raw)

conferir_md5 <- function(arquivo, esperado) {
  if (!identical(unname(tools::md5sum(arquivo)), esperado)) {
    stop("O arquivo não é o mesmo usado no relatório (MD5 diferente): ", basename(arquivo), call. = FALSE)
  }
  message("Arquivo conferido: ", basename(arquivo))
}

if (!file.exists(csv)) {
  dir.create(dirname(csv), recursive = TRUE, showWarnings = FALSE)
  zip <- tempfile(fileext = ".zip")
  options(timeout = max(3600, getOption("timeout")))
  utils::download.file(fonte$url, zip, mode = "wb")
  dentro <- grep("\\.csv$", utils::unzip(zip, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)[1]
  pasta <- tempfile("cfs_", tmpdir = dirname(csv))
  # o unzip do sistema aceita arquivos acima de 2 GB; o interno do R pode falhar
  metodo <- Sys.which("unzip")
  utils::unzip(zip, files = dentro, exdir = pasta, unzip = if (nzchar(metodo)) metodo else "internal")
  file.rename(file.path(pasta, dentro), csv)
  unlink(c(zip, pasta), recursive = TRUE)
}
conferir_md5(csv, fonte$md5_csv)
