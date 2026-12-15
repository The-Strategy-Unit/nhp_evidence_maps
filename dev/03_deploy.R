deploy <- function(server_name, app_id) {
  rsconnect::deployApp(
    appName = "nhp_evidence_maps",
    appTitle = "NHP: Models of Care evidence-map app",
    server = server_name,
    appFiles = c(
      "R/",
      "inst/",
      "NAMESPACE",
      "DESCRIPTION",
      "app.R"
    ),
    appId = app_id,
    lint = FALSE,
    forceUpdate = TRUE
  )
}

deploy(
  "connect.strategyunitwm.nhs.uk",
  "fb746f21-487e-4f61-9f3b-1eec0803a39c"
)
