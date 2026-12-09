export_markdown_module_ui <- function(id) {
  ns <- shiny::NS(id)
  tagList(
    actionButton(ns("exclude"), "Exclude modules?"),
    uiOutput(ns("modules_out")),
    selectInput(ns("file_type"), label = "Select download file type",
                choices = c("HTML" = ".html", "Quarto" = ".qmd")),
    conditionalPanel("input.file_type == '.html'",
                     bslib::input_switch(ns("render"), "Include outputs?", value = TRUE), ns = ns),
    bslib::input_task_button(ns("download"), "Download report", icon = shiny::icon("download"), type = "default"),
    div(style = "visibility: hidden;",
        downloadButton(ns("dlRMD"), "")
    )
  )
}

export_markdown_module_server <- function(id, common, parent_session, COMPONENT_MODULES) {
  moduleServer(id, function(input, output, session) {

    # create a nicely formatted list of used modules
    choices <- reactive({
      req(input$exclude > 0)
      used_modules <- names(common$meta)
      req(length(used_modules) > 0)

      choices <- list()

      components <- unique(sapply(strsplit(used_modules, "_"), `[`, 1))
      # remove setup modules
      components <- components[-which(components == "setup")]

      for (component in components) {
        module_ids <- used_modules[grepl(paste0("^", component, "_"), used_modules)]

        module_names <- sapply(module_ids, function(id) {
          COMPONENT_MODULES[[component]][[id]]$short_name
        })

        # reverse names and values
        module_names <- setNames(names(module_names), module_names)
        full_component_name <- names(COMPONENTS[COMPONENTS == component])
        choices[[full_component_name]] <- module_names
      }

      choices
    })

    # create picker with choices
    output$modules_out <- renderUI({
      req(choices())
      shinyWidgets::pickerInput(
        inputId = session$ns("selected_modules"),
        label = "Modules to include:",
        choices = choices(),
        selected = unname(unlist(choices())),
        multiple = TRUE,
        options = list(
          `selected-text-format` = "count > 3",
          `count-selected-text` = "{0} modules selected"
        )
      )
    })

    # remove all other modules when a model is deselected
    observe({
      req(choices())
      all_modules <- unname(unlist(choices()))
      selected_modules <- input$selected_modules

      not_selected <- all_modules[!(all_modules %in% selected_modules)]
      unselected_models <- not_selected[grepl("model", not_selected)]
      if (length(unselected_models) > 0){
        unselected_model_component <- unique(sapply(strsplit(unselected_models, "_"), `[`, 1))
        updated_selection <- selected_modules[!grepl(paste0(unselected_model_component, "_"), selected_modules)]
        shinyWidgets::updatePickerInput(session, "selected_modules", selected = updated_selection)
      }

    })

    # function to create report
    # GlobalEnv ensures that rmd_functions can be found
    .GlobalEnv$make_report <- function(
      export_markdown_file_type,
      export_file_path = NULL
    ) {
      # modules in the order they appear in the app. export_renv goes first in the
      # qmd so the environment is restored before running the analysis, but is
      # removed from the html as that would try to run renv::restore()
      components <- names(COMPONENT_MODULES)
      components <- components[components != "export"]
      if (export_markdown_file_type == ".qmd"){
        components <- c("export", components)
      }

      # a copy of common containing only the metadata of the selected modules so
      # that the rmd functions can check which other modules are in the report
      report_common <- common$clone()
      if (length(selected_modules) > 0){
        report_common$meta <- common$meta[names(common$meta) %in% selected_modules]
      }

      # only include modules that have been used, selected and have an Rmd
      include_module <- function(module){
        module$id %in% names(report_common$meta) && !is.null(module$rmd_file)
      }

      module_rmd <- function(module){
        rmd_vars <- list()
        if (!is.null(module$rmd_function)){
          rmd_vars <- do.call(module$rmd_function, list(report_common))
        }
        knit_params <- c(file = module$rmd_file, lapply(rmd_vars, metainsight::printVecAsis))
        c(do.call(knitr::knit_expand, knit_params), "")
      }

      # add a section header for each component to create tabs
      module_rmds <- lapply(components, function(component){
        used <- Filter(include_module, COMPONENT_MODULES[[component]])
        if (length(used) == 0) return(NULL)
        full_component_name <- names(COMPONENTS[COMPONENTS == component])
        c(glue::glue("## {full_component_name}"), "", unlist(lapply(used, module_rmd)))
      })

      quarto_header <- readLines("Rmd/quarto_header.txt")
      quarto_header <- gsub("MetaInsight placeholder", glue::glue("MetaInsight v{packageVersion('metainsight')} Session {Sys.Date()}"), quarto_header)
      intro_rmd <- knitr::knit_expand("Rmd/userReport_intro.Rmd")

      # the closing ::: ends the panel-tabset opened in the header
      combined_rmd <- c(quarto_header, intro_rmd, "", unlist(module_rmds), ":::")
      combined_rmd <- unlist(strsplit(combined_rmd, "\n"))

      # fix any very long lines
      long_lines <- which(nchar(combined_rmd) > 1000)
      for (l in rev(long_lines)){
        combined_rmd <- append(combined_rmd[-l], strwrap(combined_rmd[l], 1000), l - 1)
      }

      # remove blank lines
      idx <- with(rle(combined_rmd == ""), rep(seq_along(lengths), lengths))
      combined_rmd <- combined_rmd[!duplicated(idx) | combined_rmd != ""]

      result_file <- export_file_path

      if (export_markdown_file_type == ".qmd") {
        writeLines(combined_rmd, result_file, useBytes = TRUE)
      } else {
        if (render_html){
          # reuse fitted models from the session rather than refitting them.
          # the code is still shown, but the chunks that fit the models are not
          # evaluated and the objects are loaded from the session instead
          cacheable <- c("configured_data", "subsetted_data",
                         "bayes_model_all", "bayes_model_sub",
                         "bayes_anohe_all", "bayes_anohe_sub",
                         "bayes_nodesplit_all", "bayes_nodesplit_sub",
                         "baseline_model", "covariate_model")
          session_objects <- Filter(function(x) !is.null(common[[x]]), cacheable)

          if (length(session_objects) > 0){
            cache_file <- tempfile(pattern = "session_objects_", fileext = ".rds")
            saveRDS(mget(session_objects, envir = common), cache_file)
            on.exit(unlink(cache_file), add = TRUE)

            # don't evaluate the chunks that create the cached objects
            chunk_starts <- grep("^```\\{r", combined_rmd)
            assign_pattern <- paste0("^(", paste(session_objects, collapse = "|"), ") <- ")
            fit_chunks <- chunk_starts[grepl(assign_pattern, combined_rmd[chunk_starts + 1])]
            for (start in rev(fit_chunks)){
              combined_rmd <- append(combined_rmd, "#| eval: false", start)
            }

            load_chunk <- c("```{r}",
                            "#| include: false",
                            glue::glue("list2env(readRDS('{basename(cache_file)}'), envir = environment())"),
                            "```")
            # insert after the library(metainsight) chunk in the introduction
            first_chunk_end <- which(combined_rmd == "```")
            first_chunk_end <- first_chunk_end[first_chunk_end > chunk_starts[1]][1]
            combined_rmd <- append(combined_rmd, load_chunk, first_chunk_end)
          }

          combined_file_path <- tempfile(pattern = paste0("combined_"),
                                         fileext = ".qmd")
          writeLines(combined_rmd, combined_file_path)
          on.exit(unlink(combined_file_path), add = TRUE)

          quarto::quarto_render(
            input = combined_file_path,
            output_format = "html"
          )

          output_file <- gsub("\\.qmd$", ".html", combined_file_path)
          file.copy(output_file, result_file)
        } else {
          combined_file_path <- tempfile(pattern = paste0("combined_"),
                                 fileext = ".md")
          combined_rmd[grep("^```\\{r", combined_rmd)] <- "``` r"
          writeLines(combined_rmd, combined_file_path)
          on.exit(unlink(combined_file_path), add = TRUE)
          quarto::quarto_render(
            input = combined_file_path,
            output_format = "html"
          )
          output_file <- gsub("\\.md$", ".html", combined_file_path)
          file.copy(output_file, result_file)
        }
      }
      result_file
    }

    # not ideal, but can't find a method to pass to the function
    observe({
      export_markdown_file_type <<- input$file_type
      render_html <<- input$render
      if (is.null(input$selected_modules)){
        selected_modules <<- c()
      } else {
        # always include setup modules
        selected_modules <<- c("setup_load", "setup_configure", "setup_exclude", input$selected_modules)
      }
    })

    # task that calls the function
    task <- ExtendedTask$new(function(){
      export_file_path <<- tempfile(pattern = paste0("combined_"),
                                 fileext = export_markdown_file_type)
      mirai::mirai(make_report(
        export_markdown_file_type,
        export_file_path
      ), globalenv())
    }) |> bslib::bind_task_button("download")

    # start the task
    observeEvent(input$download, {
      # objects from running tasks are incomplete so would be missing from the report
      status <- unlist(lapply(common$tasks, function(x){x$status()}))
      if (any(status == "running")){
        common$logger |> writeLog(type = "error", "Please wait for all analyses to finish before downloading the report")
        return()
      }
      show_loading_modal("Preparing download...")
      task$invoke()
      results$resume()
    })

    # wait for the file to be prepared and then trigger the download
    # if in testing set an input value to use when the download is ready
    results <- observe({
      if (task$status() == "success") {
        results$suspend()
        if (isTRUE(getOption("shiny.testmode"))) {
          shinyjs::runjs("Shiny.setInputValue('export_markdown-complete', 'complete');")
        } else {
          shinyjs::click("dlRMD")
        }
        close_loading_modal()
      }
      if (task$status() == "error"){
        results$suspend()
        common$logger |> writeLog(type = "error", "An error occurred trying to produce the download")
        close_loading_modal()
      }
    })

    ## handler for R Markdown download
    output$dlRMD <- downloadHandler(
      filename = function() {
        paste0("metainsight-session-", Sys.Date(), input$file_type)
      },
      content = function(file) {
        on.exit(unlink(task$result()))
        file.copy(task$result(), file)
      }
    )

  }
)}
