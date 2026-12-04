### FORMATTING #

#' Create a formatted string for a vector. This is to be used in test method where using `!!` fails to give a useful output.
#'
#' @param vector Vector to display
#' @return The formatted string for the vector
format_vector_to_string <- function(vector) {
  return(capture.output(dput(vector)))
}

# removes igraph IDs from gemtc model outputs which are not reproducible
#' @param result gemtc model output
#' @return The model output with the igraph IDs removed
remove_igraph <- function(result){

  graph_to_comparable <- function(g) {
    list(
      vertices = igraph::V(g)$name,
      edges = igraph::as_edgelist(g),
      vertex_attributes = igraph::vertex_attr(g),
      edge_attributes = igraph::edge_attr(g),
      graph_attributes = igraph::graph_attr(g),
      directed = igraph::is_directed(g)
    )
  }

  result$mtcResults$model$tree <- graph_to_comparable(result$mtcResults$model$tree)
  result$mtcRelEffects$model$tree <- graph_to_comparable(result$mtcRelEffects$model$tree)
  result$rel_eff_tbl <- as.data.frame(result$rel_eff_tbl)

  result
}

# Function to extract text content from each SVG in HTML file
extract_svg_text_from_html <- function(html_file) {
  html_doc <- xml2::read_html(html_file)

  svg_nodes <- xml2::xml_find_all(html_doc, "//svg")

  svg_text_list <- lapply(svg_nodes, function(svg_node) {
    text_nodes <- xml2::xml_find_all(svg_node, ".//text")
    text_content <- xml2::xml_text(text_nodes)
    return(text_content)
  })

  return(svg_text_list)
}

extract_svg_text_from_svg <- function(svg){
  doc <- xml2::read_html(svg)
  text_nodes <- xml2::xml_find_all(doc, ".//text")
  xml2::xml_text(text_nodes)
}


### PLOTTING #

validate_plot <- function(file_path) {
  img <- magick::image_read(file_path)
  return(magick::image_info(img)$width > 0)  # Check if the image has a valid width
}

test_plot_downloads <- function(app, module, pair = TRUE) {
  if (pair){
    download_all_id <- paste0(module, "-download_all")
    download_sub_id <- paste0(module, "-download_sub")

    app$set_inputs("download_format" = "png")
    png_all <- app$get_download(download_all_id)
    png_sub <- app$get_download(download_sub_id)
    expect_gt(file.info(png_all)$size, 1000)
    expect_gt(file.info(png_sub)$size, 1000)
    expect_true(validate_plot(png_all))
    expect_true(validate_plot(png_sub))

    unlink(c(png_all, png_sub))

  } else {
    download_id <- paste0(module, "-download")

    app$set_inputs("download_format" = "png")
    png <- app$get_download(download_id)
    expect_gt(file.info(png)$size, 1000)
    expect_true(validate_plot(png))

    unlink(png)
  }
}

# similar to above, but for bayes modules which use submodules
test_bayes_plot_downloads <- function(app, module, plot_id, dual = TRUE) {
  download_all_id <- paste0(module, "-all-download", plot_id)

  app$set_inputs("download_format" = "png")
  png_all <- app$get_download(download_all_id)
  expect_gt(file.info(png_all)$size, 1000)
  expect_true(validate_plot(png_all))

  unlink(png_all)

}



### SHINYTEST2 #

## Timeout handling and diagnostics ----

# TRUE for the errors shinytest2/chromote raise when a wait runs out of time
is_timeout_error <- function(e) {
  inherits(e, "e2e_timeout") || grepl("timed? ?out", conditionMessage(e), ignore.case = TRUE)
}

e2e_timeout_error <- function(message) {
  structure(class = c("e2e_timeout", "error", "condition"),
            list(message = message, call = sys.call(-1)))
}

# whether the Shiny session has ended (e.g. after an unhandled server error)
app_disconnected <- function(app) {
  isTRUE(tryCatch(app$get_js("$('#shiny-disconnected-overlay').length > 0"), error = function(e) TRUE))
}

# Save the app log and a screenshot after a timeout so CI failures can be diagnosed.
# Files go to $E2E_DIAGNOSTICS_DIR (uploaded as an artifact on CI), the tail of the
# log is printed to the test output, and a GitHub annotation is added on CI.
save_e2e_diagnostics <- function(app, label, error) {
  if (!isTRUE(getOption("metainsight.e2e_diagnostics", TRUE))) return(invisible())

  dir <- Sys.getenv("E2E_DIAGNOSTICS_DIR", file.path(tempdir(), "e2e-diagnostics"))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  test_name <- tryCatch(testthat::get_reporter()$.context, error = function(e) NULL)
  stem <- file.path(dir, paste0(
    gsub("[^A-Za-z0-9_-]+", "_", paste(c(test_name, label), collapse = "-")),
    "-", format(Sys.time(), "%H%M%OS3")
  ))

  disconnected <- app_disconnected(app)
  log_lines <- tryCatch(utils::capture.output(print(app$get_logs())), error = function(e) paste("Could not get logs:", conditionMessage(e)))
  writeLines(c(paste("Error:", conditionMessage(error)),
               paste("Session disconnected:", disconnected),
               "", log_lines),
             paste0(stem, "-log.txt"))
  try(app$get_screenshot(paste0(stem, ".png")), silent = TRUE)

  message("\n--- shinytest2 timeout in ", label, " (session disconnected: ", disconnected, ") ---\n",
          "Diagnostics saved to ", stem, "-log.txt\n",
          paste(utils::tail(log_lines, 40), collapse = "\n"))
  if (Sys.getenv("GITHUB_ACTIONS") == "true") {
    cat(sprintf("::warning title=shinytest2 timeout::%s: %s (disconnected: %s)\n",
                label, gsub("[\r\n]+", " ", conditionMessage(error)), disconnected))
  }
  invisible()
}

# evaluate a shinytest2 call, saving diagnostics before rethrowing a timeout
with_e2e_diagnostics <- function(app, label, code) {
  tryCatch(code, error = function(e) {
    if (is_timeout_error(e)) save_e2e_diagnostics(app, label, e)
    stop(e)
  })
}

# suppress diagnostics, e.g. for attempts that will be retried
without_e2e_diagnostics <- function(code) {
  old <- options(metainsight.e2e_diagnostics = FALSE)
  on.exit(options(old))
  code
}

## AppDriver used by all e2e tests ----

# Behaves like shinytest2::AppDriver, except that:
# - the timeout defaults to `e2e_timeout`
# - upload_file() waits until the server has received the file. shinytest2 only
#   waits for outputs to change (or 3 seconds), so a following click could reach
#   the server before the upload, e.g. setup_load would then load the default data
#   and setup_reload would error.
# - timeouts in waits and downloads save diagnostics (see save_e2e_diagnostics())
MetaInsightAppDriver <- R6::R6Class(
  "MetaInsightAppDriver",
  inherit = shinytest2::AppDriver,
  cloneable = FALSE,
  public = list(
    initialize = function(..., timeout = e2e_timeout) {
      super$initialize(..., timeout = timeout)
    },
    upload_file = function(..., wait_ = TRUE, timeout_ = 3000) {
      input_id <- names(list(...))[1]
      with_e2e_diagnostics(self, paste("upload_file", input_id),
                           super$upload_file(..., wait_ = wait_, timeout_ = timeout_))
      if (isTRUE(wait_)) self$wait_for_value(input = input_id)
      invisible(self)
    },
    wait_for_value = function(...) with_e2e_diagnostics(self, "wait_for_value", super$wait_for_value(...)),
    wait_for_js = function(...) with_e2e_diagnostics(self, "wait_for_js", super$wait_for_js(...)),
    wait_for_idle = function(...) with_e2e_diagnostics(self, "wait_for_idle", super$wait_for_idle(...)),
    get_download = function(...) with_e2e_diagnostics(self, "get_download", super$get_download(...))
  )
)

## App interactions ----

# Reload from a save file and close the alert.
# The upload is confirmed server-side before clicking Load. If the success alert
# does not appear, wait for as long as the loading spinner is showing (so a slow
# load is never started twice), otherwise upload and click again.
reload_app <- function(app, path, attempts = 3, step_timeout = 30000) {
  app$set_inputs(tabs = "setup")
  app$wait_for_idle(1000)
  app$set_inputs(setupSel = "setup_reload")

  last_error <- NULL
  for (attempt in seq_len(attempts)) {
    loaded <- tryCatch({
      without_e2e_diagnostics({
        app$upload_file("setup_reload-load_session" = path)
        # the button is only shown once the server has the file
        app$wait_for_js("$('#setup_reload-goLoad_session').is(':visible')", timeout = step_timeout)
        app$click("setup_reload-goLoad_session")
        wait_for_reload_alert(app, step_timeout)
      })
      TRUE
    }, error = function(e) {
      if (!is_timeout_error(e) || app_disconnected(app)) {
        # retrying cannot help if the session has ended
        save_e2e_diagnostics(app, "reload_app", e)
        stop(e)
      }
      last_error <<- e
      message("reload_app: attempt ", attempt, " of ", attempts, " timed out: ", conditionMessage(e))
      FALSE
    })
    if (loaded) {
      app$click(selector = ".confirm")
      return(invisible(app))
    }
  }

  save_e2e_diagnostics(app, "reload_app", last_error)
  stop(e2e_timeout_error(paste("Session reload did not complete after", attempts, "attempts:",
                               conditionMessage(last_error))))
}

# wait for the alert shown after loading, extending the wait while the loading spinner is showing
wait_for_reload_alert <- function(app, step_timeout) {
  deadline <- Sys.time() + e2e_timeout / 1000
  repeat {
    shown <- tryCatch({
      app$wait_for_js("$('.sweet-alert.visible').length > 0", timeout = step_timeout)
      TRUE
    }, error = function(e) if (is_timeout_error(e)) FALSE else stop(e))
    if (shown) return(invisible())
    still_loading <- isTRUE(app$get_js("$('#shiny-modal').length > 0"))
    if (!still_loading || Sys.time() > deadline) {
      stop(e2e_timeout_error(paste0("Timed out waiting for the session reload alert (still loading: ", still_loading, ")")))
    }
  }
}

# Click on study lines in the exclusions forest plot. Several studies are clicked in a
# single call so they always fall within the same debounce window and trigger one update.
click_setup_exclude <- function(app, studies){
  app$run_js(glue::glue('
  {jsonlite::toJSON(studies)}.forEach(function(study) {{
    var elem = document.querySelector(\'[data-study-name="\' + study + \'"]\');
    if (elem) {{
      elem.dispatchEvent(new MouseEvent("click", {{
        bubbles: true,
        cancelable: true,
        view: window
      }}));
    }}
  }});'))
}

# Clear a `<module>-complete` input before triggering a module again, so that a later
# wait_for_value() waits for the new run instead of returning the previous value
reset_complete <- function(app, input_id) {
  app$run_js(glue::glue("Shiny.setInputValue('{input_id}', null);"))
}
