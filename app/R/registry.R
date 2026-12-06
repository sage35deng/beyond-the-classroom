#' Module registry: the names that `layout:` in app-config.yml may use
#'
#' Every entry is `list(ui = function(id), server = function(id, state, data, config, hover))`.
#' To swap a panel: write `R/mod_<name>.R`, add it here, and point a `layout:` slot at the new name.
#' @noRd
module_registry <- function() {
  list(
    map = list(ui = mod_map_ui, server = mod_map_server),
    region_profile = list(ui = mod_region_profile_ui, server = mod_region_profile_server),
    school_table = list(ui = mod_school_table_ui, server = mod_school_table_server),
    expectation_ribbon = list(ui = mod_expectation_ribbon_ui, server = mod_expectation_ribbon_server),
    school_card_a = list(ui = mod_school_card_ui, server = school_card_server("a")),
    school_card_b = list(ui = mod_school_card_ui, server = school_card_server("b")),
    peer_list = list(ui = mod_peer_list_ui, server = mod_peer_list_server),
    comet_strips = list(ui = mod_comet_strips_ui, server = mod_comet_strips_server),
    comet_guide = list(ui = mod_comet_guide_ui, server = mod_comet_guide_server)
  )
}

#' Does a layout slot depend on the drill-down level? (`{ontario: [...], region: [...], city: [...]}`)
#' @noRd
is_level_spec <- function(spec) is.list(spec) && !is.null(names(spec))

#' Build the UI for one layout slot: a stack of modules, or (for level-dependent slots) an output that shows
#' the stack for the current level.
#' @noRd
slot_ui <- function(slot_id, spec) {
  if (is_level_spec(spec)) return(shiny::uiOutput(slot_id, class = "btc-slot btc-stack"))
  stack_ui(slot_id, unlist(spec))
}

#' @noRd
stack_ui <- function(slot_id, names) {
  registry <- module_registry()
  shiny::div(class = "btc-slot btc-stack",
             lapply(names, function(n) registry[[n]]$ui(paste(slot_id, n, sep = "-"))))
}

#' Start the servers for one slot (each module once), and for level-dependent slots render the visible stack.
#' @noRd
mount_slot_servers <- function(slot_id, spec, state, data, config, hover, output) {
  registry <- module_registry()
  for (name in unique(unlist(spec))) {
    registry[[name]]$server(paste(slot_id, name, sep = "-"), state, data, config, hover)
  }
  if (is_level_spec(spec)) {
    output[[slot_id]] <- shiny::renderUI({
      registry <- module_registry()
      names <- unlist(spec[[current_level(state)]])
      lapply(names, function(n) registry[[n]]$ui(paste(slot_id, n, sep = "-")))
    })
  }
}
