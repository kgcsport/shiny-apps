# Run the shared two-action game interface with the classic classroom labels.
game_app <- new.env(parent = environment())
game_app$coordination_variant <- "prisoners_dilemma"
game_paths <- c("../price-war/app.R", "apps/price-war/app.R", "/srv/shiny-server/price-war/app.R")
source(game_paths[file.exists(game_paths)][1], local = game_app, chdir = TRUE)$value
