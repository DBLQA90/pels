# Abre a aplicação a partir da pasta do repositório (p. ex. o ZIP do GitHub):
#   shiny::runApp()   ou   Rscript -e "shiny::runApp()"
pkgload::load_all(".", helpers = FALSE, quiet = TRUE)
pels_app()
