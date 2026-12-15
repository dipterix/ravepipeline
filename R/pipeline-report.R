
pipeline_report_list <- function(
    pipe_dir = Sys.getenv("RAVE_PIPELINE", ".")
    # out_dir = file.path(pipe_dir, "reports")
) {

  pipe_dir <- activate_pipeline(pipe_dir)

  # DIPSAUS DEBUG START
  # pipe_dir <- activate_pipeline(pipe_dir, debug = TRUE)

  # save_yaml(
  #   file = '/Users/dipterix/Dropbox (Personal)/projects/rave-pipelines/modules/power_explorer/report-list.yaml',
  #   list(
  #     list(
  #       name = "report-id",
  #       label = "My Report Title",
  #       entry = "main.Rmd",
  #       fork_policy = NULL
  #     )
  #   )
  # )

  # check the possible reports
  report_config <- file.path(pipe_dir, "report-list.yaml")
  if (!file.exists(report_config)) {
    return(list())
  }
  report_config <- as.list(yaml::read_yaml(report_config))

  report_config <- lapply(report_config, function(item) {

    if (is.character(item)) {
      if (length(item) != 1 || is.na(item) || !nzchar(item)) { return(NULL) }
      entry_path <- file.path(pipe_dir, item)
      if (!file.exists(entry_path)) { return(NULL) }
      return(list(
        name = basename(entry_path),
        label = basename(entry_path),
        entry = item,
        fork_policy = "default"
      ))
    }
    if (!is.list(item) || length(item$entry) != 1 || is.na(item$entry) || !is.character(item$entry)) { return(NULL) }
    entry_path <- file.path(pipe_dir, item$entry)
    if (!file.exists(entry_path)) { return(NULL) }

    if (is.null(item$name)) {
      item$name <- basename(entry_path)
    }
    if (is.null(item$label)) {
      item$label <- basename(entry_path)
    }
    if (length(item$fork_policy) == 0) {
      item$fork_policy <- "default"
    }
    return(item)
  })

  report_config <- report_config[!vapply(report_config, is.null, FALSE)]
  list(
    pipeline_path = pipe_dir,
    report_configurations = report_config
  )

}

pipeline_report_by_name <- function(
    name,
    pipe_dir = Sys.getenv("RAVE_PIPELINE", ".")) {

  report_list <- pipeline_report_list(pipe_dir = pipe_dir)
  pipe_dir <- report_list$pipeline_path
  reports <- report_list$report_configurations
  if (!length(reports)) {
    stop("This pipeline does not have any report template available.")
  }
  report_names <- unlist(lapply(reports, "[[", "name"))
  report_idx <- which(report_names %in% name)

  if (!length(report_idx)) {
    stop("Unable to find report ", sQuote(name), ". Available reports are: ", paste(sQuote(report_names), collapse = ", "), ".")
  }

  report <- reports[[report_idx[[1]]]]
  report$pipeline_path <- pipe_dir
  return(report)
}

pipeline_report_generate <- function(
    name, output_format = "auto", clean = FALSE,
    theme = "flatly", ..., code_folding = c("hide", "none", "show"),
    self_contained = TRUE, toc = TRUE, toc_depth = 3L,
    toc_float = TRUE,
    output_dir = NULL, work_dir = output_dir, attributes = list(),
    callback = NULL,
    pipe_dir = Sys.getenv("RAVE_PIPELINE", ".")) {

  code_folding <- match.arg(code_folding)

  if (!is.null(callback)) {
    if (!is.function(callback)) {
      stop("`callback` must be a function, got: ", typeof(callback))
    }
    if (length(formals(callback)) != 1L) {
      stop("`callback` must accept exactly 1 argument (output_dir), but it has ", length(formals(callback)), " formal argument(s).")
    }
  }

  require_package("rmarkdown")

  report <- pipeline_report_by_name(name = name, pipe_dir = pipe_dir)
  pipe_dir <- report$pipeline_path
  pipeline_name <- attr(pipe_dir, "target_name")

  pipeline <- pipeline_from_path(pipe_dir)

  # output_name <- format(x = Sys.time(), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  datetime <- format(x = Sys.time(), format = "%y%m%dT%H%M%S")
  report_filename <- sprintf(
    "report-%s_datetime-%s_%s",
    gsub("[_\\.\\-]", "", report$name),
    datetime,
    pipeline_name
  )

  attributes <- as.list(attributes)
  attributes$type <- "widget"
  attributes$module <- "standalone_report"
  attributes$report_name <- attributes$name
  attributes$report_module <- pipeline_name
  attributes$report_filename <- report_filename
  attributes <- as.list(attributes[!names(attributes) %in% ""])

  if (length(output_dir) != 1 || is.na(output_dir)) {
    output_dir <- file.path(pipe_dir, "reports")
  } else {
    output_dir <- file.path(output_dir, report_filename)
  }

  if (length(work_dir) != 1 || is.na(work_dir)) {
    # work_dir <- file.path(cache_root(), "ravepipeline-reports", report_filename)
    work_dir <- file.path(tempdir(), report_filename)
  }
  dir_create2(work_dir)

  fork_policy <- report$fork_policy
  if (length(fork_policy) == 1) {
    pipeline <- pipeline$fork(
      path = file.path(work_dir, "pipeline"),
      policy = fork_policy
    )
  }

  report_template_path <- file.path(pipeline$pipeline_path, report$entry)
  if (!file.exists(report_template_path)) {
    report_template_path_orig <- file.path(report$pipeline_path, report$entry)
    file.copy(report_template_path_orig, report_template_path, overwrite = TRUE)
  }

  # Check objects to embed
  embed_targets <- unique(c("settings", report$embed_targets))
  embed_settings <- list(
    pipeline_path = pipeline$pipeline_path,
    targets = embed_targets
  )

  # output_format = rmarkdown::html_document(
  #   toc = TRUE, toc_depth = 3, toc_float = list(collapsed=TRUE),
  #   df_print = 'kable',
  #   theme = 'spacelab'
  # )

  custom_css <- "report_styles.css"
  if (!file.exists(file.path(pipeline$pipeline_path, custom_css))) {
    custom_css <- NULL
  }

  custom_js <- "report_script.js"
  if (!file.exists(file.path(pipeline$pipeline_path, custom_js))) {
    custom_js <- NULL
  }

  # The style sheet reaches the report through the dependency below, by its
  # absolute path. Not as the `css` option: `rmarkdown` runs `pandoc` in
  # `intermediates_dir`, which has no copy of the file
  output_options <- list(
    theme = theme,
    code_folding = code_folding,
    self_contained = self_contained,
    toc = toc,
    toc_depth = as.integer(toc_depth),
    toc_float = toc_float
  )


  # rmarkdown depends on htmltools
  htmltools <- asNamespace("htmltools")
  extra_dependencies <- list(htmltools$htmlDependency(
    name = "report-user-deps",
    version = as.character(pipeline$description$Version),
    src = list(file = format(pipeline$pipeline_path)),
    meta = list(
      `rave-report-name` = format(name),
      `rave-report-module_id` = format(pipeline_name),
      `rave-report-datetime` = strftime(Sys.time())
    ),
    script = custom_js,
    stylesheet = custom_css,
    all_files = FALSE
  ))

  if (identical(output_format, "auto")) {
    # output_format <- "rmarkdown::html_document"
    if (package_installed("distill")) {
      output_format <- "distill::distill_article"
    } else {
      output_format <- "rmarkdown::html_document"
    }
  }
  if (identical(output_format, "distill::distill_article")) {
    output_options$code_folding <- !identical(code_folding, "show")
  }

  workdir <- dirname(report_template_path)
  call_args <- list(
    input = report_template_path,
    output_format = output_format,
    output_file = file.path(work_dir, "report.html"),
    output_options = output_options,
    intermediates_dir = file.path(work_dir, "intermediate"),
    knit_root_dir = workdir,
    clean = clean,
    ...
  )

  envvars <- list(
    TAR_WARN = "false",
    TAR_ASK = "false",
    SHIDASHI_USING_MCP = Sys.getenv("SHIDASHI_USING_MCP", unset = "")
  )
  try(silent = TRUE, {
    envvars$RSTUDIO_PANDOC <- register_pandoc()
  })

  job_id <- start_job(
    fun = function(
      call_args, source_path, output_dir, attributes, embed_settings,
      extra_dependencies = NULL, callback = NULL
    ) {

      Sys.setenv("RAVE_REPORT_ACTIVE" = "true")
      on.exit({ Sys.unsetenv("RAVE_REPORT_ACTIVE") }, add = TRUE, after = FALSE)

      # Print system environment, but avoid it when MCP tool is called by shidashi
      if (!identical(tolower(Sys.getenv("SHIDASHI_USING_MCP", unset = "")), "true")) {
        cat("==== System environment =============\n")
        sys_env <- Sys.getenv()
        sys_nms <- names(sys_env)
        sys_env <- sys_env[
          grepl(
            "^(RAVE|SHIDASHI|DIPSAUS|RPYMAT|RETICULATE|RSTUDIO_PANDOC|TAR_)",
            sys_nms,
            ignore.case = TRUE
          ) & !grepl(
            "(KEY|TOKEN|SECRET|PASS|AUTH|CRED)",
            sys_nms,
            ignore.case = TRUE
          )
        ]
        print(sys_env)
      }

      cat("=====================================\n")

      rmarkdown <- asNamespace("rmarkdown")
      ravepipeline <- asNamespace("ravepipeline")

      ravepipeline$register_pandoc()

      if (length(call_args$output_format) == 1 && is.character(call_args$output_format)) {
        tryCatch(
          {
            output_format_txt <- call_args$output_format
            output_format_lang <- str2lang(output_format_txt)
            output_options <- call_args$output_options

            # Must be a list of deps
            output_options$extra_dependencies <- extra_dependencies
            call <- as.call(c(list(output_format_lang), output_options))
            message("Using the following output format call:")
            print(call)

            # output_format_generator <- eval(output_format_lang, envir = new.env(parent = rmarkdown))
            call_args$output_format <- eval(call, envir = new.env(parent = rmarkdown))
          },
          error = function(e) {
            warning(e)
          }
        )
      }


      do.call(rmarkdown$render, call_args)

      dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

      # copy work_dir to output_dir
      source_path <- normalizePath(source_path, winslash = "/")
      output_dir <- normalizePath(output_dir, winslash = "/")

      # To avoid same-path copy
      if (output_dir != source_path) {
        try({
          file.copy(
            from = source_path,
            to = output_dir,
            overwrite = TRUE,
            recursive = TRUE
          )

          unlink(source_path, recursive = TRUE, force = TRUE)
        })
        path <- file.path(output_dir, basename(source_path), "report.html")
      } else {
        path <- file.path(output_dir, "report.html")
      }

      if (file.exists(path)) {
        # Embed targets

        # Load pipeline
        pipeline <- ravepipeline$pipeline_from_path(embed_settings$pipeline_path)

        # embed variables
        embedding <- structure(
          names = embed_settings$targets,
          lapply(embed_settings$targets, function(embed_target) {
            if (embed_target == "settings") {
              var <- pipeline$get_settings()
              var <- var[vapply(var, function(v) {
                !inherits(v, "key_missing")
              }, FALSE)]
            } else {
              var <- pipeline[embed_target, ifnotfound = NULL, simplify = TRUE]
            }

            if (is.null(var) || inherits(var, "key_missing")) {
              message("Missing embedding target ",
                      sQuote(embed_target),
                      ": NULL or missing")
              return(NULL)
            }
            res <- tryCatch(
              {
                res <- jsonlite::toJSON(
                  var, dataframe = "rows", matrix = "rowmajor", null = "null",
                  na = "null", to_file = NULL, auto_unbox = TRUE, force = TRUE
                )
                message("Found embedding target ",
                        sQuote(embed_target),
                        ", nchars=",
                        nchar(res))
                res
              },
              error = function(e) {
                message("Unable to embed target ",
                        sQuote(embed_target),
                        ": Cannot serialize to JSON")
                NULL
              }
            )
            return(res)
          })
        )

        embedding <- embedding[!vapply(embedding, is.null, logical(1L))]
        embedding$.info <- jsonlite::toJSON(
          list(
            created_at = strftime(Sys.time(), "%y%m%dT%H%M%S"),
            pipeline_name = pipeline$pipeline_name,
            pipeline_details = pipeline$description
          ),
          dataframe = "rows",
          matrix = "rowmajor",
          null = "null",
          na = "null",
          to_file = NULL,
          auto_unbox = TRUE,
          force = TRUE
        )

        if (length(embedding)) {
          message("Embedding targets: ", paste(names(embedding), collapse = ", "))
          ravepipeline$html_embed_write(
            html_path = path,
            missing_action = "ignore",
            json_string = embedding
          )
        }

      }

      result <- structure(
        path,
        params = attributes,
        class = c("fs_path", "character")
      )

      if (is.function(callback)) {
        callback_errored <- FALSE
        callback_result <- tryCatch(
          callback(output_dir),
          error = function(e) {
            callback_errored <<- TRUE
            e
          }
        )
        attr(result, "callback_result") <- callback_result
        if (callback_errored) {
          attr(result, "callback_errored") <- TRUE
        }

      }

      Sys.unsetenv("RAVE_REPORT_ACTIVE")

      return(result)

    },
    fun_args = list(
      call_args = call_args,
      source_path = work_dir,
      output_dir = output_dir,
      attributes = attributes,
      embed_settings = embed_settings,
      extra_dependencies = extra_dependencies,
      callback = callback
    ),
    packages = "rmarkdown",
    workdir = workdir,
    name = report_filename,
    method = "rs_job",
    envvars = envvars
  )

  return(job_id)
}
