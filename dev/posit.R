detach("package:pws", unload = TRUE)
remotes::install_github("stuart-coles1111/pws",force=TRUE)

rsconnect::deployApp(
    appDir = "inst/posit/pws_apps_hub",
    appName = "hub_app"
)

rsconnect::deployApp(
    appDir = "inst/shiny/pws_explorer",
    appName = "stats_lab"
)

rsconnect::deployApp(
    appDir = "inst/shiny/app_activity1",
    appName = "app-activity-1"
)


https://bujx5j-stuart-coles.shinyapps.io/hub_app/
