# Publica o armazém (inst/dados) como anexo de uma versão (release) do GitHub e
# aponta a aplicação para ela (inst/dados.dcf, que entra no git).
#
#   Rscript pipe/publicar.R [tag=dados-AAAAMMDD]
#
# Precisa do gh (GitHub CLI) autenticado com acesso ao repositório. Os dados
# ficam fora do histórico do git: cada atualização é uma versão nova, e as
# antigas continuam disponíveis.

args <- commandArgs(trailingOnly = TRUE)
tag <- sub("^tag=", "", grep("^tag=", args, value = TRUE))
if (length(tag) == 0) tag <- paste0("dados-", format(Sys.Date(), "%Y%m%d"))
repo <- "DBLQA90/pels"
pasta <- file.path("inst", "dados")
fich <- list.files(pasta, pattern = "\\.parquet$|^construido\\.txt$", full.names = TRUE)
stopifnot(file.exists(file.path(pasta, "pop.parquet")))

zip <- file.path(tempdir(), "dados.zip")
unlink(zip)
utils::zip(zip, fich, flags = "-j9X")
md5 <- unname(tools::md5sum(zip))
construido <- if (file.exists(file.path(pasta, "construido.txt"))) readLines(file.path(pasta, "construido.txt")) else ""
notas <- paste0("Armazém de dados do pels, construído em ", construido, " a partir do INE, do Portal da Transparência do SNS, do IEFP e do geopt (pipe/tudo.R).")

gh <- function(...) {
  out <- suppressWarnings(system2("gh", c(...), stdout = TRUE, stderr = TRUE))
  if (!is.null(attr(out, "status")) && attr(out, "status") != 0) stop(paste(out, collapse = "\n"), call. = FALSE)
  out
}
gh("release", "create", tag, shQuote(zip), "--repo", repo, "--title", tag, "--notes", shQuote(notas))
id <- gh("api", paste0("repos/", repo, "/releases/tags/", tag), "--jq", shQuote(".assets[] | select(.name == \"dados.zip\") | .id"))
write.dcf(data.frame(tag = tag, repo = repo, id = id[[1]], md5 = md5), file.path("inst", "dados.dcf"))
message("Publicado ", tag, " (", round(file.size(zip) / 1024), " KB). Faça commit de inst/dados.dcf.")
