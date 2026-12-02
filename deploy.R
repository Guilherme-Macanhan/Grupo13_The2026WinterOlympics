# deploy.R - publica o app no shinyapps.io
library(rsconnect)

# antes, conectar a conta (shinyapps.io > Account > Tokens):
# rsconnect::setAccountInfo(name = "SEU_USUARIO", token = "SEU_TOKEN", secret = "SEU_SECRET")

rsconnect::deployApp(
  appDir   = ".",
  appFiles = c("app.R", "R", "dados", "www"),
  appName  = "olimpiadas-inverno-2026",
  appTitle = "Milão-Cortina 2026"
)
