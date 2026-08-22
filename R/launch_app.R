#' Launch the Interactive agriDesignR Shiny Application
#'
#' Opens the full interactive web dashboard for pre-experimental planning,
#' greenhouse layout generation, mixed model diagnostics, automated remedies,
#' publication plots, and automated scientific reports in your default web browser.
#'
#' @param port The TCP port that the application should listen on (optional).
#' @param launch.browser Logical, whether to automatically launch the default web browser (default = `TRUE`).
#' @param host The IPv4 address that the application should listen on (default = `"127.0.0.1"`).
#'
#' @return Runs the Shiny application. This function does not return a value until the app is closed.
#'
#' @examples
#' \dontrun{
#'   # Launch the interactive GUI
#'   launch_app()
#' }
#'
#' @export
launch_app <- function(port = NULL, launch.browser = TRUE, host = "127.0.0.1") {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required to launch the interactive application. Please install it with install.packages('shiny').", call. = FALSE)
  }
  if (!requireNamespace("bslib", quietly = TRUE)) {
    stop("Package 'bslib' is required for the application theme. Please install it with install.packages('bslib').", call. = FALSE)
  }
  
  app_dir <- system.file("shiny_app", package = "agriDesignR")
  
  # Fallback for local development or source loading
  if (app_dir == "" || !file.exists(file.path(app_dir, "app.R"))) {
    alt_dir <- file.path("/Users/paullopez/Documents/Paquete_R_diseno", "inst", "shiny_app")
    if (file.exists(file.path(alt_dir, "app.R"))) {
      app_dir <- alt_dir
    } else {
      stop("Could not locate the Shiny application directory. Please reinstall 'agriDesignR'.", call. = FALSE)
    }
  }
  
  message("Starting agriDesignR interactive dashboard...")
  shiny::runApp(app_dir, port = port, launch.browser = launch.browser, host = host)
}
