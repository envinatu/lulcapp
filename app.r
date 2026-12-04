# ==============================================================================
# UNIFIED SHINY APPLICATION: LULC VISUALIZATION, TRANSITION DIAGRAMS AND MAPS
# ==============================================================================
# Author  : Marcelo F. Amores-Palma
# Date    : 2026-04-03
# Data    : Selected dynamically from study-area / collection folders
#
# Modules :
#   1. LULC Classification : stacked / single-category bar charts (interactive)
#   2. LULC Transitions    : alluvial (Sankey-type) diagrams of land-cover change,
#                            with flows colored by an origin -> destination gradient
#   3. Map Viewer          : pre-rendered PNG maps with zoom and pan
#
# Required structure (relative to the app directory):
#   - lulc/<study area>/Collection n [of MapBiomas country]/coverage/LULC_coverage.xlsx
#   - lulc/<study area>/Collection n [of MapBiomas country]/transitions/LULC_transitions.xlsx
#   - lulc/<study area>/Collection n [of MapBiomas country]/col_lulc.clr
#   - PNG maps may be absent; the affected module reports that no maps exist.
#
# Expected Excel columns:
#   coverage    : Year, Category, Area_KM2, Percentage  (ID is optional)
#   transitions : Transition_Period, Category_Y1, Category_Y2, Area_KM2
#                 (ID_Y1 / ID_Y2 are used when present)
#
# Design notes:
#   - Legends, selectors, years, transitions and intervals are derived from the
#     data; classes without data are never displayed.
#   - Category order and colors follow the .clr file in every module.
#   - The application starts even if a folder or file is missing; the affected
#     module displays an informative message instead of failing.
# ==============================================================================


# ------------------------------------------------------------------------------
# 1. LIBRARIES
# ------------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(shiny)
  library(readxl)
  library(ggplot2)
  library(plotly)
  library(dplyr)
  library(tidyr)
  library(scales)
  if (requireNamespace("svglite", quietly = TRUE)) library(svglite)
})


# ------------------------------------------------------------------------------
# 2. GLOBAL CONFIGURATION
# ------------------------------------------------------------------------------

# 2.1 Defaults and source metadata -----------------------------------------------
APP_CONFIG <- list(
  default_study_area = "High Andean Peru",
  default_collection = "Collection 4",
  source_urls       = c(
    Peru = "https://peru.mapbiomas.org/",
    Ecuador = "https://ecuador.mapbiomas.org/"
  ),
  author_name      = "Marcelo F. Amores-Palma",
  author_url       = "https://github.com/envinatu"
)

# 2.2 Study-area and collection discovery --------------------------------------
APP_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
LULC_DATA_DIR <- file.path(APP_ROOT, "lulc")
APP_DATA_ROOT <- if (dir.exists(LULC_DATA_DIR)) {
  normalizePath(LULC_DATA_DIR, winslash = "/", mustWork = TRUE)
} else APP_ROOT

normalize_data_root <- function(root) {
  if (length(root) != 1 || is.na(root) || !nzchar(root) || !dir.exists(root)) {
    return(NULL)
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  root_dirs <- list.dirs(root, recursive = FALSE, full.names = TRUE)
  nested_data_roots <- root_dirs[tolower(basename(root_dirs)) == "lulc"]
  if (length(nested_data_roots) == 1) {
    root <- normalizePath(nested_data_roots, winslash = "/", mustWork = TRUE)
  }
  root
}

read_size_limit_mb <- function(variable, default) {
  value <- suppressWarnings(as.numeric(Sys.getenv(variable, as.character(default))))
  if (length(value) != 1 || !is.finite(value) || value <= 0) default else value
}

APP_MAX_UPLOAD_MB <- read_size_limit_mb("LULC_MAX_UPLOAD_MB", 512)
APP_MAX_EXTRACTED_MB <- read_size_limit_mb("LULC_MAX_EXTRACTED_MB", 4096)
options(shiny.maxRequestSize = APP_MAX_UPLOAD_MB * 1024^2)

APP_DATA_RESERVED_DIRS <- c(
  ".git", ".Rproj.user", "coverage", "transitions", "docs", "www",
  "renv", "packrat", "node_modules"
)

discover_study_areas <- function(root = APP_DATA_ROOT) {
  if (length(root) != 1 || is.na(root) || !nzchar(root) || !dir.exists(root)) {
    return(character(0))
  }
  dirs <- list.dirs(root, recursive = FALSE, full.names = FALSE)
  reserved_dirs <- if (identical(
    tolower(normalizePath(root, winslash = "/", mustWork = TRUE)),
    tolower(APP_ROOT)
  )) APP_DATA_RESERVED_DIRS else c(".git", ".Rproj.user")
  dirs <- dirs[
    !startsWith(dirs, ".") &
      !tolower(dirs) %in% tolower(reserved_dirs)
  ]
  sort(dirs)
}

discover_collections <- function(study_area, root = APP_DATA_ROOT) {
  if (length(study_area) != 1 || is.na(study_area) || !nzchar(study_area)) {
    return(character(0))
  }
  if (length(root) != 1 || is.na(root) || !nzchar(root) || !dir.exists(root)) {
    return(character(0))
  }
  study_area_dir <- file.path(root, study_area)
  if (!dir.exists(study_area_dir)) return(character(0))
  dirs <- list.dirs(study_area_dir, recursive = FALSE, full.names = FALSE)
  dirs <- dirs[grepl("^Collection\\s+[0-9]+(\\s+of\\s+.+)?$", dirs,
                     ignore.case = TRUE)]
  if (length(dirs) == 0) return(character(0))
  collection_number <- suppressWarnings(as.numeric(sub(
    "^Collection\\s+([0-9]+).*$", "\\1", dirs, ignore.case = TRUE
  )))
  dirs[order(collection_number, tolower(dirs), na.last = TRUE)]
}

default_study_area <- function(study_areas = discover_study_areas(),
                               root = APP_DATA_ROOT) {
  if (length(study_areas) == 0) return(NULL)
  configured <- APP_CONFIG$default_study_area
  if (configured %in% study_areas &&
      length(discover_collections(configured, root)) > 0) {
    return(configured)
  }
  with_collections <- study_areas[vapply(
    study_areas, function(area) length(discover_collections(area, root)) > 0,
    logical(1)
  )]
  if (length(with_collections) > 0) with_collections[1] else study_areas[1]
}

default_collection <- function(study_area,
                               collections = discover_collections(study_area, root),
                               root = APP_DATA_ROOT) {
  if (length(collections) == 0) return(NULL)
  configured <- APP_CONFIG$default_collection
  if (configured %in% collections) return(configured)
  configured_number <- suppressWarnings(as.integer(sub(
    "^Collection\\s+([0-9]+).*$", "\\1", configured, ignore.case = TRUE
  )))
  collection_numbers <- suppressWarnings(as.integer(sub(
    "^Collection\\s+([0-9]+).*$", "\\1", collections, ignore.case = TRUE
  )))
  configured_match <- which(collection_numbers == configured_number)
  if (length(configured_match) == 1) return(collections[configured_match])
  collections[length(collections)]
}

source_country <- function(study_area, collection) {
  collection_country <- if (length(collection) == 1 && !is.na(collection)) {
    collection_prefix <- paste0(
      "^Collection[[:space:]]+[0-9]+[[:space:]]+of[[:space:]]+",
      "MapBiomas[[:space:]]+"
    )
    if (grepl(collection_prefix, collection, ignore.case = TRUE)) {
      trimws(sub(collection_prefix, "", collection, ignore.case = TRUE))
    } else ""
  } else ""
  if (nzchar(collection_country)) return(collection_country)
  
  known_countries <- names(APP_CONFIG$source_urls)
  area_tokens <- strsplit(tolower(study_area), "[^[:alnum:]]+")[[1]]
  area_match <- known_countries[tolower(known_countries) %in% area_tokens]
  if (length(area_match)) return(area_match[1])
  area_words <- strsplit(trimws(study_area), "\\s+")[[1]]
  if (length(area_words)) tail(area_words, 1) else ""
}

source_url_for <- function(study_area, collection) {
  country <- source_country(study_area, collection)
  if (!nzchar(country)) return(NULL)
  known_index <- match(country, names(APP_CONFIG$source_urls))
  if (!is.na(known_index)) {
    return(unname(APP_CONFIG$source_urls[known_index]))
  }
  country_slug <- tolower(gsub("[^A-Za-z0-9]+", "", country))
  if (!nzchar(country_slug)) return(NULL)
  paste0("https://", country_slug, ".mapbiomas.org/")
}

make_dataset_config <- function(study_area = NULL, collection = NULL,
                                root = APP_DATA_ROOT,
                                resource_scope = "default") {
  if (length(study_area) != 1 || is.na(study_area) || !nzchar(study_area)) {
    study_area <- NULL
  }
  if (length(collection) != 1 || is.na(collection) || !nzchar(collection)) {
    collection <- NULL
  }
  collection_root <- if (!is.null(study_area) && !is.null(collection)) {
    file.path(root, study_area, collection)
  } else NULL
  folder_path <- function(folder) {
    if (is.null(collection_root)) NULL else file.path(collection_root, folder)
  }
  coverage_dir <- folder_path("coverage")
  transitions_dir <- folder_path("transitions")
  clr_candidate <- if (is.null(collection_root)) NULL else {
    file.path(collection_root, "col_lulc.clr")
  }
  clr_file <- if (!is.null(clr_candidate) && file.exists(clr_candidate)) {
    clr_candidate
  } else NULL
  source_url <- if (is.null(study_area)) NULL else {
    source_url_for(study_area, collection)
  }
  
  list(
    study_area = study_area,
    collection = collection,
    data_root = root,
    resource_scope = resource_scope,
    collection_root = collection_root,
    coverage_dir = coverage_dir,
    transitions_dir = transitions_dir,
    coverage_xlsx = if (is.null(coverage_dir)) NULL else {
      file.path(coverage_dir, "LULC_coverage.xlsx")
    },
    transitions_xlsx = if (is.null(transitions_dir)) NULL else {
      file.path(transitions_dir, "LULC_transitions.xlsx")
    },
    clr_file = clr_file,
    area_label = if (is.null(study_area)) "" else study_area,
    collection_label = if (is.null(collection)) "No collection selected" else collection,
    source_name = if (is.null(study_area)) {
      "MapBiomas"
    } else {
      country <- source_country(study_area, collection)
      if (nzchar(country)) paste("MapBiomas", country) else paste("MapBiomas", study_area)
    },
    source_url = source_url,
    author_name = APP_CONFIG$author_name,
    author_url = APP_CONFIG$author_url
  )
}

map_resource_prefix <- function(study_area, collection, map_folder,
                                resource_scope = "default") {
  encode <- function(x) {
    paste(sprintf("%02x", as.integer(charToRaw(enc2utf8(x)))), collapse = "")
  }
  paste("maps", encode(resource_scope), encode(study_area),
        encode(collection), encode(map_folder), sep = "_")
}

safe_file_component <- function(x) {
  if (length(x) != 1 || is.na(x) || !nzchar(x)) return("area")
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) "area" else x
}

collection_label_for_footer <- function(config) {
  if (is.null(config$collection)) {
    return(paste("No collection selected for", config$area_label))
  }
  label <- config$collection_label
  country_source <- config$source_name
  if (identical(country_source, "MapBiomas") ||
      grepl(tolower(country_source), tolower(label), fixed = TRUE)) {
    return(label)
  }
  paste(label, "of", country_source)
}

collection_footer_ui <- function(config) {
  label <- collection_label_for_footer(config)
  source_name <- config$source_name
  if (is.null(config$collection) || identical(source_name, "MapBiomas") ||
      is.null(config$source_url) || !nzchar(config$source_url)) {
    return(label)
  }
  source_start <- regexpr(tolower(source_name), tolower(label), fixed = TRUE)[1]
  if (source_start < 1) return(label)
  prefix <- if (source_start > 1) substr(label, 1, source_start - 1) else ""
  linked_source <- tags$a(
    substr(label, source_start, nchar(label)), href = config$source_url,
    target = "_blank"
  )
  tagList(prefix, linked_source)
}

dataset_footer_text <- function(config) {
  if (is.null(config$collection)) {
    return(collection_label_for_footer(config))
  }
  paste("Based on", collection_label_for_footer(config))
}

add_dataset_footer <- function(plot, config) {
  plot +
    labs(caption = dataset_footer_text(config)) +
    theme(
      plot.caption = element_text(size = 8, hjust = 1, color = "grey40"),
      plot.margin = margin(t = 8, r = 10, b = 8, l = 10)
    )
}

export_map_with_footer <- function(source_path, output_path, config) {
  caption <- dataset_footer_text(config)
  
  if (requireNamespace("magick", quietly = TRUE)) {
    magick_export <- tryCatch({
      map_image <- magick::image_read(source_path)[1]
      image_size <- magick::image_info(map_image)
      footer_height <- max(40L, round(image_size$width[1] * 0.035))
      footer <- magick::image_blank(
        width = image_size$width[1], height = footer_height, color = "white"
      )
      footer <- magick::image_annotate(
        footer, caption, gravity = "east", location = "+12+0",
        size = max(10, round(image_size$width[1] * 0.012)), color = "#666666"
      )
      result <- magick::image_append(c(map_image, footer), stack = TRUE)
      magick::image_write(result, path = output_path, format = "png")
      TRUE
    }, error = function(e) FALSE)
    if (isTRUE(magick_export)) return(invisible(output_path))
  }
  
  if (requireNamespace("png", quietly = TRUE)) {
    raster <- png::readPNG(source_path)
    image_height <- dim(raster)[1]
    image_width <- dim(raster)[2]
    if (length(dim(raster)) == 3 && dim(raster)[3] == 2) {
      gray <- raster[, , 1]
      alpha <- raster[, , 2]
      raster <- array(
        c(gray, gray, gray, alpha),
        dim = c(image_height, image_width, 4)
      )
    }
    footer_height <- max(36L, round(image_width * 0.03))
    grDevices::png(
      filename = output_path, width = image_width,
      height = image_height + footer_height, units = "px", res = 96,
      bg = "white", type = "cairo"
    )
    device_open <- TRUE
    on.exit(if (device_open) grDevices::dev.off(), add = TRUE)
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(
      xscale = c(0, image_width), yscale = c(0, image_height + footer_height)
    ))
    grid::grid.raster(
      raster,
      x = grid::unit(image_width / 2, "native"),
      y = grid::unit(footer_height + image_height / 2, "native"),
      width = grid::unit(image_width, "native"),
      height = grid::unit(image_height, "native"),
      interpolate = FALSE
    )
    grid::grid.rect(
      x = grid::unit(image_width / 2, "native"),
      y = grid::unit(footer_height / 2, "native"),
      width = grid::unit(image_width, "native"),
      height = grid::unit(footer_height, "native"),
      gp = grid::gpar(fill = "white", col = NA)
    )
    grid::grid.text(
      caption,
      x = grid::unit(image_width - 12, "native"),
      y = grid::unit(footer_height / 2, "native"),
      just = "right", gp = grid::gpar(col = "#666666", fontsize = 8)
    )
    grid::popViewport()
    grDevices::dev.off()
    device_open <- FALSE
    return(invisible(output_path))
  }
  
  stop("Map export with a footer requires the R package 'magick' or 'png'.")
}

new_resource_scope <- function(session_scope) {
  token <- gsub("[^A-Za-z0-9]", "", basename(tempfile()))
  paste0(session_scope, "_", token)
}

select_dataset_root <- function(root, mode, resource_scope, current = NULL) {
  root <- normalize_data_root(root)
  study_areas <- discover_study_areas(root)
  study_area <- if (!is.null(current$study_area) &&
                    current$study_area %in% study_areas) {
    current$study_area
  } else {
    default_study_area(study_areas, root)
  }
  collections <- if (is.null(study_area)) character(0) else {
    discover_collections(study_area, root)
  }
  collection <- if (length(current$collection) == 1 &&
                    !is.na(current$collection) &&
                    current$collection %in% collections) {
    current$collection
  } else {
    default_collection(study_area, collections, root)
  }
  list(
    data_mode = mode,
    data_root = root,
    resource_scope = resource_scope,
    study_area = study_area,
    collection = collection
  )
}

resolve_uploaded_data_root <- function(extracted_root, archive_names) {
  archive_names <- gsub("\\\\", "/", archive_names)
  lulc_roots <- character(0)
  for (entry in archive_names) {
    parts <- strsplit(entry, "/", fixed = TRUE)[[1]]
    parts <- parts[nzchar(parts) & parts != "."]
    lulc_index <- which(tolower(parts) == "lulc")
    if (length(lulc_index) > 0) {
      lulc_roots <- c(
        lulc_roots,
        paste(parts[seq_len(lulc_index[1])], collapse = "/")
      )
    }
  }
  lulc_roots <- unique(lulc_roots[nzchar(lulc_roots)])
  if (length(lulc_roots) == 0) {
    return(list(root = NULL, error = "The ZIP must contain a top-level lulc directory."))
  }
  if (length(lulc_roots) > 1) {
    return(list(root = NULL, error = "The ZIP contains more than one lulc directory."))
  }
  if (!identical(tolower(lulc_roots[1]), "lulc")) {
    return(list(root = NULL, error = "The ZIP must contain lulc/ at its top level."))
  }
  candidate <- file.path(extracted_root, "lulc")
  if (!dir.exists(candidate)) {
    candidate <- file.path(extracted_root, basename(lulc_roots[1]))
  }
  if (!dir.exists(candidate)) {
    return(list(root = NULL, error = "The ZIP does not contain a readable data directory."))
  }
  candidate <- normalizePath(candidate, winslash = "/", mustWork = TRUE)
  if (is.null(candidate) || length(discover_study_areas(candidate)) == 0) {
    return(list(root = NULL, error = "No study-area folders were found in the ZIP."))
  }
  has_collections <- any(vapply(discover_study_areas(candidate), function(area) {
    length(discover_collections(area, candidate)) > 0
  }, logical(1)))
  if (!has_collections) {
    return(list(root = NULL, error = "No collection folders were found under lulc/."))
  }
  list(root = candidate, error = NULL)
}

extract_dataset_archive <- function(zip_path, workspace) {
  archive <- tryCatch(utils::unzip(zip_path, list = TRUE), error = function(e) NULL)
  if (is.null(archive) || nrow(archive) == 0) {
    return(list(root = NULL, directory = NULL, error = "The ZIP file could not be read."))
  }
  archive_names <- gsub("\\\\", "/", as.character(archive$Name))
  unsafe_path <- grepl("^/|^[A-Za-z]:|(^|/)\\.\\.(/|$)", archive_names)
  if (any(unsafe_path)) {
    return(list(root = NULL, directory = NULL,
                error = "The ZIP contains an unsafe file path."))
  }
  if (anyDuplicated(tolower(archive_names))) {
    return(list(root = NULL, directory = NULL,
                error = "The ZIP contains duplicate file paths."))
  }
  file_entries <- !grepl("/$", archive_names)
  expanded_bytes <- suppressWarnings(as.numeric(archive$Length))
  expanded_bytes[!is.finite(expanded_bytes)] <- 0
  if (sum(file_entries) > 100000 ||
      sum(expanded_bytes, na.rm = TRUE) > APP_MAX_EXTRACTED_MB * 1024^2) {
    return(list(root = NULL, directory = NULL,
                error = "The ZIP exceeds the permitted file count or extracted size."))
  }
  
  extraction_dir <- tempfile(pattern = "dataset-", tmpdir = workspace)
  if (!dir.create(extraction_dir, recursive = TRUE, showWarnings = FALSE)) {
    return(list(root = NULL, directory = NULL,
                error = "A temporary directory could not be created."))
  }
  extracted <- tryCatch(
    utils::unzip(zip_path, exdir = extraction_dir, junkpaths = FALSE),
    error = function(e) NULL
  )
  if (is.null(extracted)) {
    unlink(extraction_dir, recursive = TRUE, force = TRUE)
    return(list(root = NULL, directory = NULL, error = "The ZIP could not be extracted."))
  }
  extracted_paths <- list.files(
    extraction_dir, recursive = TRUE, full.names = TRUE,
    all.files = TRUE, include.dirs = TRUE
  )
  canonical_root <- normalizePath(extraction_dir, winslash = "/", mustWork = TRUE)
  canonical_paths <- normalizePath(
    extracted_paths, winslash = "/", mustWork = FALSE
  )
  if (any(!startsWith(tolower(canonical_paths),
                      paste0(tolower(canonical_root), "/")))) {
    unlink(extraction_dir, recursive = TRUE, force = TRUE)
    return(list(root = NULL, directory = NULL,
                error = "The ZIP extracted a path outside its temporary directory."))
  }
  resolved <- resolve_uploaded_data_root(extraction_dir, archive_names)
  if (is.null(resolved$root)) {
    unlink(extraction_dir, recursive = TRUE, force = TRUE)
    return(list(root = NULL, directory = NULL, error = resolved$error))
  }
  list(root = resolved$root, directory = extraction_dir, error = NULL)
}

data_directory_controls_ui <- function(ns, selection) {
  controls <- list(
    selectInput(
      ns("data_directory_mode"), "Data directory",
      choices = c("Default" = "default", "Custom" = "custom"),
      selected = selection$data_mode
    )
  )
  if (identical(selection$data_mode, "custom")) {
    controls <- c(controls, list(
      helpText("Upload a ZIP containing the same lulc folder structure used by the default directory."),
      fileInput(ns("custom_data_archive"), "Upload data ZIP", accept = ".zip")
    ))
    if (is.null(selection$data_root)) {
      controls <- c(controls, list(helpText(
        "The ZIP must contain a lulc folder with study areas and their collection folders."
      )))
    } else {
      controls <- c(controls, list(helpText(
        paste(
          "Using custom data:", basename(selection$data_root),
          "The ZIP stays available while switching modes during this session."
        )
      )))
    }
  }
  do.call(tagList, controls)
}

dataset_controls_ui <- function(ns, selection) {
  root <- selection$data_root
  study_areas <- discover_study_areas(root)
  controls <- list(data_directory_controls_ui(ns, selection))
  if (length(study_areas) == 0) {
    controls <- c(controls, list(helpText(
      "No study-area directories are available in the selected data directory."
    )))
    return(do.call(tagList, c(controls, list(hr()))))
  }
  selected_area <- selection$study_area
  if (is.null(selected_area) || !selected_area %in% study_areas) {
    selected_area <- default_study_area(study_areas, root)
  }
  collections <- discover_collections(selected_area, root)
  selected_collection <- selection$collection
  if (length(selected_collection) != 1 || is.na(selected_collection) ||
      !selected_collection %in% collections) {
    selected_collection <- default_collection(selected_area, collections, root)
  }
  controls <- c(controls, list(selectInput(
    ns("study_area"), "Study area", choices = study_areas,
    selected = selected_area
  )))
  if (length(collections) > 0) {
    controls <- c(controls, list(selectInput(
      ns("collection"), "Collection", choices = collections,
      selected = selected_collection
    )))
  } else {
    controls <- c(controls, list(helpText(
      paste("No collections are available for", selected_area, "yet.")
    )))
  }
  do.call(tagList, c(controls, list(hr())))
}

bind_dataset_controls <- function(input, dataset_selection, session_scope,
                                  upload_workspace,
                                  session_resources) {
  cache_selection <- function(selection) {
    selections <- session_resources$selections
    selections[[selection$data_mode]] <- selection
    session_resources$selections <- selections
    invisible(selection)
  }
  
  register_custom_root <- function(root, current) {
    if (is.null(root)) return(current)
    if (!identical(root, current$data_root) ||
        !identical(current$data_mode, "custom")) {
      resource_scope <- new_resource_scope(session_scope)
      prefixes <- register_collection_map_resources(root, resource_scope)
      session_resources$prefixes <- unique(c(session_resources$prefixes, prefixes))
      updated <- select_dataset_root(root, "custom", resource_scope, current)
      dataset_selection(updated)
      showNotification("Custom data ZIP loaded.", type = "message")
      return(updated)
    }
    current
  }
  
  observeEvent(input$data_directory_mode, {
    mode <- input$data_directory_mode
    if (!mode %in% c("default", "custom")) return()
    current <- dataset_selection()
    if (identical(current$data_mode, mode)) return()
    cache_selection(current)
    if (identical(mode, "default")) {
      saved_default <- session_resources$selections$default
      restored <- select_dataset_root(
        APP_DATA_ROOT, "default", "default", saved_default
      )
    } else {
      saved_custom <- session_resources$selections$custom
      if (is.null(saved_custom) || is.null(saved_custom$data_root)) {
        restored <- list(
          data_mode = "custom", data_root = NULL,
          resource_scope = session_scope, study_area = NULL, collection = NULL
        )
      } else {
        restored <- select_dataset_root(
          saved_custom$data_root, "custom", saved_custom$resource_scope,
          saved_custom
        )
      }
    }
    cache_selection(restored)
    dataset_selection(restored)
  }, ignoreInit = TRUE)
  
  observeEvent(input$custom_data_archive, {
    req(input$custom_data_archive$datapath)
    if (!identical(dataset_selection()$data_mode, "custom")) return()
    if (!grepl("\\.zip$", input$custom_data_archive$name, ignore.case = TRUE)) {
      showNotification("Select a ZIP archive of the data directory.", type = "error")
      return()
    }
    archive_size <- file.info(input$custom_data_archive$datapath)$size
    if (!is.finite(archive_size) || archive_size > APP_MAX_UPLOAD_MB * 1024^2) {
      showNotification(
        paste("The ZIP exceeds the", APP_MAX_UPLOAD_MB, "MB upload limit."),
        type = "error"
      )
      return()
    }
    result <- extract_dataset_archive(
      input$custom_data_archive$datapath, upload_workspace
    )
    if (is.null(result$root)) {
      showNotification(result$error, type = "error", duration = NULL)
      return()
    }
    previous_uploads <- session_resources$uploads
    session_resources$uploads <- result$directory
    updated <- register_custom_root(result$root, dataset_selection())
    cache_selection(updated)
    obsolete_uploads <- setdiff(previous_uploads, result$directory)
    if (length(obsolete_uploads) > 0) {
      unlink(obsolete_uploads, recursive = TRUE, force = TRUE)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$study_area, {
    study_area <- input$study_area
    current <- dataset_selection()
    areas <- discover_study_areas(current$data_root)
    if (is.null(study_area) || !study_area %in% areas) return()
    collections <- discover_collections(study_area, current$data_root)
    collection <- current$collection
    if (is.null(collection) || !collection %in% collections) {
      collection <- default_collection(study_area, collections, current$data_root)
    }
    updated <- current
    updated$study_area <- study_area
    updated$collection <- collection
    if (!identical(updated, current)) {
      dataset_selection(updated)
      cache_selection(updated)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$collection, {
    current <- dataset_selection()
    study_area <- input$study_area
    areas <- discover_study_areas(current$data_root)
    if (is.null(study_area) || !study_area %in% areas) {
      study_area <- current$study_area
    }
    collections <- discover_collections(study_area, current$data_root)
    collection <- input$collection
    if (is.null(collection) || !collection %in% collections) return()
    updated <- current
    updated$study_area <- study_area
    updated$collection <- collection
    if (!identical(updated, current)) {
      dataset_selection(updated)
      cache_selection(updated)
    }
  }, ignoreInit = TRUE)
}

# 2.4 Sankey (alluvial) diagram appearance ---------------------------------------
SANKEY_CONFIG <- list(
  stratum_width    = 1/12,  # width of the vertical strata (x-axis units)
  flow_alpha       = 0.75,  # flow opacity over the white background (1 = solid)
  gradient_slices  = 40,    # max. slices per flow used to draw the color gradient
  max_total_slices = 8000,  # upper bound of slices per stage pair (speed guard)
  legend_text_size = 13,    # legend label size (pt)
  label_font_size  = 4.2    # readable rotated in-stratum label size (mm)
)


# ------------------------------------------------------------------------------
# 3. COMMON FUNCTIONS
# ------------------------------------------------------------------------------

# 3.1 Normalize category names for matching against the legend ------------------
normalize_name <- function(x) {
  x <- as.character(x)
  x <- sub("^[0-9.]+\\s+", "", trimws(x))                       # drop "1.1. " prefix
  x <- gsub("\\s*\\(beta\\)\\s*$", "", x, ignore.case = TRUE)   # drop "(beta)" tag
  tolower(trimws(x))
}

# 3.2 Normalize class IDs (e.g., 3, "3", "3.0" -> "3") --------------------------
clean_id <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("\\.0+$", "", x)
  x[!is.na(x) & x == ""] <- NA_character_
  x
}

# 3.3 Read the .clr legend file ------------------------------------------------
# Line format: ID  R  G  B  [Alpha]  Label.
# Returns a data.frame (in file order) with columns:
#   id, hex, label (original), name (label without numeric prefix / "(beta)"),
#   key (normalized name), order (position in the file).
# Returns NULL if the file is missing or contains no valid entries.
read_clr <- function(clr_path) {
  if (!file.exists(clr_path)) {
    warning("CLR file not found. A default palette will be used.")
    return(NULL)
  }
  
  lines <- readLines(clr_path, encoding = "UTF-8", warn = FALSE)
  lines <- lines[trimws(lines) != ""]
  
  pattern <- "^\\s*(\\d+)\\s+(\\d+)\\s+(\\d+)\\s+(\\d+)\\s*(.*)$"
  lines   <- lines[grepl(pattern, lines)]
  
  if (length(lines) == 0) {
    warning("The .clr file does not contain valid entries. A default palette will be used.")
    return(NULL)
  }
  
  m <- regmatches(lines, regexec(pattern, lines))
  labels <- trimws(vapply(m, `[`, character(1), 6))
  for (i in seq_along(labels)) {
    alpha_parts <- regmatches(
      labels[i], regexec("^([0-9]{1,3})\\s+(.+)$", labels[i])
    )[[1]]
    if (length(alpha_parts) == 3 &&
        suppressWarnings(as.integer(alpha_parts[2])) <= 255) {
      labels[i] <- trimws(alpha_parts[3])
    }
  }
  clr <- data.frame(
    id    = vapply(m, `[`, character(1), 2),
    R     = as.numeric(vapply(m, `[`, character(1), 3)),
    G     = as.numeric(vapply(m, `[`, character(1), 4)),
    B     = as.numeric(vapply(m, `[`, character(1), 5)),
    label = labels,
    stringsAsFactors = FALSE
  )
  clr <- clr[is.finite(clr$R) & is.finite(clr$G) & is.finite(clr$B) &
               clr$R >= 0 & clr$R <= 255 & clr$G >= 0 & clr$G <= 255 &
               clr$B >= 0 & clr$B <= 255 & nzchar(clr$label), , drop = FALSE]
  if (nrow(clr) == 0) {
    warning("The .clr file does not contain valid RGB entries. A default palette will be used.")
    return(NULL)
  }
  
  clr$hex   <- rgb(clr$R, clr$G, clr$B, maxColorValue = 255)
  clr$name  <- trimws(gsub("\\s*\\(beta\\)\\s*$", "",
                           sub("^[0-9.]+\\s+", "", clr$label), ignore.case = TRUE))
  clr$key   <- normalize_name(clr$name)
  clr$order <- seq_len(nrow(clr))
  clr[, c("id", "hex", "label", "name", "key", "order")]
}

# 3.4 Match categories to legend entries ----------------------------------------
# Returns, for each category, the row index in the legend (NA if not found).
# Matching priority:
#   (1) class ID (if supplied),
#   (2) full legend label (e.g., "1.1. Forest"), which disambiguates classes
#       whose names are repeated at different hierarchical levels,
#   (3) normalized class name (prefix, "(beta)" tag and case ignored).
match_clr <- function(categories, clr, ids = NULL) {
  categories <- as.character(categories)
  hit <- rep(NA_integer_, length(categories))
  if (is.null(clr) || length(categories) == 0) return(hit)
  
  if (!is.null(ids)) {
    hit <- match(clean_id(ids), clr$id)
  }
  miss <- is.na(hit)
  if (any(miss)) {
    for (i in which(miss)) {
      candidates <- which(tolower(trimws(clr$label)) ==
                            tolower(trimws(categories[i])))
      if (length(candidates) == 1) hit[i] <- candidates
    }
  }
  miss <- is.na(hit)
  if (any(miss)) {
    for (i in which(miss)) {
      candidates <- which(clr$key == normalize_name(categories[i]))
      if (length(candidates) == 1) hit[i] <- candidates
    }
  }
  hit
}

# 3.5 Build a named color palette for a set of categories -----------------------
# Categories without a match in the legend receive a fallback color.
build_palette <- function(categories, clr, ids = NULL) {
  categories <- as.character(categories)
  colors <- setNames(rep(NA_character_, length(categories)), categories)
  
  hit <- match_clr(categories, clr, ids)
  colors[!is.na(hit)] <- clr$hex[hit[!is.na(hit)]]
  
  missing_idx <- is.na(colors)
  if (any(missing_idx)) {
    colors[missing_idx] <- grDevices::hcl.colors(sum(missing_idx), palette = "Set3")
  }
  colors
}

# 3.6 Order categories following the legend order -------------------------------
# Categories not found in the legend are appended at the end, preserving their
# order of appearance.
order_by_clr <- function(categories, clr, ids = NULL) {
  keep       <- !duplicated(as.character(categories))
  categories <- as.character(categories)[keep]
  if (!is.null(ids)) ids <- ids[keep]
  if (is.null(clr)) return(categories)
  
  hit <- match_clr(categories, clr, ids)
  pos <- ifelse(is.na(hit), Inf, clr$order[hit])
  categories[order(pos, seq_along(categories))]
}

# 3.7 First non-empty / non-NA value ---------------------------------------------
first_non_na <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) return(NA_character_)
  x[1]
}

single_category_id <- function(x) {
  ids <- unique(clean_id(x))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 1) ids else NA_character_
}

# 3.8 Format areas (km²) with accuracy adapted to magnitude ---------------------
fmt_area <- function(x) {
  digits <- if (all(is.na(x)) || max(x, na.rm = TRUE) >= 100) 0 else 1
  fmt_local_number(x, digits = digits)
}

fmt_local_number <- function(x, digits = 2) {
  x <- suppressWarnings(as.numeric(x))
  formatted <- formatC(
    x, format = "f", digits = digits, big.mark = " ", decimal.mark = ","
  )
  if (digits > 0) {
    has_decimal <- grepl(",", formatted, fixed = TRUE)
    formatted[has_decimal] <- sub("0+$", "", formatted[has_decimal])
    formatted[has_decimal] <- sub(",$", "", formatted[has_decimal])
  }
  formatted[is.na(x)] <- "N/A"
  formatted
}

# Sankey hover labels and table values use a fixed precision while preserving
# exact zeros as "0". Percent signs are kept separate from their values.
fmt_sankey_number <- function(x) {
  if (length(x) != 1) return("N/A")
  x <- suppressWarnings(as.numeric(x))
  if (!is.finite(x)) return("N/A")
  if (x == 0) return("0")
  formatC(x, format = "f", digits = 3, big.mark = " ", decimal.mark = ",")
}

fmt_sankey_area <- function(x) {
  if (length(x) != 1 || !is.finite(suppressWarnings(as.numeric(x)))) return("N/A")
  paste0(fmt_sankey_number(x), " km²")
}

fmt_sankey_percent <- function(x) {
  if (length(x) != 1 || !is.finite(suppressWarnings(as.numeric(x)))) return("N/A")
  paste0(fmt_sankey_number(x), " %")
}

fmt_sankey_signed_area <- function(x) {
  if (length(x) != 1 || !is.finite(suppressWarnings(as.numeric(x)))) return("N/A")
  x <- as.numeric(x)
  sign <- if (x > 0) "+" else if (x < 0) "−" else ""
  paste0(sign, fmt_sankey_area(abs(x)))
}

fmt_sankey_signed_percent <- function(x) {
  if (length(x) != 1 || !is.finite(suppressWarnings(as.numeric(x)))) return("N/A")
  x <- as.numeric(x)
  sign <- if (x > 0) "+" else if (x < 0) "−" else ""
  paste0(sign, fmt_sankey_percent(abs(x)))
}

# 3.9 Developer signature (shared footer) ----------------------------------------
dev_signature <- function(config) {
  context_text <- if (is.null(config$collection)) {
    area_text <- if (is.null(config$study_area)) "any study area" else config$study_area
    paste("No collection selected for", area_text)
  } else {
    tagList("Based on ", collection_footer_ui(config))
  }
  tagList(
    hr(),
    tags$p(
      "Developed by ",
      tags$a(config$author_name, href = config$author_url, target = "_blank"),
      tags$br(),
      context_text,
      style = "text-align: right; font-size: 12px; color: gray;"
    )
  )
}

# 3.10 Stack the strata of every stage (alluvial diagram) -----------------------
# Input : LODES data.frame (alluvium_id, x, Category, Origin_Category, Area_KM2).
# Output: one row per stage x category with its area, percentage and vertical
#         extent. Stacking starts at y = 0 with the LAST category level at the
#         bottom, so the first level (first in the .clr) is at the top.
stack_strata <- function(lodes_df) {
  lodes_df %>%
    group_by(x, Category) %>%
    summarise(Area_KM2 = sum(Area_KM2), .groups = "drop") %>%
    group_by(x) %>%
    mutate(Percentage = Area_KM2 / sum(Area_KM2) * 100) %>%
    ungroup() %>%
    arrange(x, desc(as.integer(Category))) %>%
    group_by(x) %>%
    mutate(y_end   = cumsum(Area_KM2),
           y_start = lag(y_end, default = 0),
           y_mid   = (y_start + y_end) / 2) %>%
    ungroup()
}

# 3.11 Build gradient flow polygons (alluvial diagram) --------------------------
# Every flow between two consecutive stages (origin category -> destination
# category) is drawn as a ribbon with a smooth (cosine) shape. The ribbon is
# cut into thin vertical slices whose color is interpolated from the origin
# color (left) to the destination color (right), so each flow keeps the true
# legend colors of both of its ends. The opacity is simulated by blending the
# color with white (opaque slices avoid visible seams where slices overlap).
#
# Inputs:
#   lodes_df  : LODES data.frame (see stack_strata)
#   strata_df : output of stack_strata(lodes_df)
# Returns one row per visible link, including the exact ribbon geometry used by
# both the renderer and cursor hit-testing.
build_flow_links <- function(lodes_df, strata_df) {
  stages <- sort(unique(lodes_df$x))
  if (length(stages) < 2) return(NULL)
  
  top_lookup <- setNames(strata_df$y_end,
                         paste(strata_df$x, as.character(strata_df$Category), sep = "||"))
  links_list <- vector("list", length(stages) - 1)
  for (i in seq_len(length(stages) - 1)) {
    k0 <- stages[i]
    k1 <- stages[i + 1]
    left <- lodes_df %>%
      filter(x == k0) %>%
      transmute(alluvium_id, from = Category, Area_KM2)
    right <- lodes_df %>%
      filter(x == k1) %>%
      transmute(alluvium_id, to = Category)
    
    links <- inner_join(left, right, by = "alluvium_id") %>%
      group_by(from, to) %>%
      summarise(Area = sum(Area_KM2), .groups = "drop") %>%
      mutate(k0 = k0, k1 = k1,
             top_from = unname(top_lookup[paste(k0, as.character(from), sep = "||")]),
             top_to   = unname(top_lookup[paste(k1, as.character(to),   sep = "||")]))
    
    links <- links %>%
      group_by(from) %>%
      arrange(as.integer(to), .by_group = TRUE) %>%
      mutate(a1 = top_from - (cumsum(Area) - Area),
             a0 = a1 - Area) %>%
      ungroup() %>%
      group_by(to) %>%
      arrange(as.integer(from), .by_group = TRUE) %>%
      mutate(b1 = top_to - (cumsum(Area) - Area),
             b0 = b1 - Area) %>%
      ungroup()
    
    links_list[[i]] <- links
  }
  
  links_all <- bind_rows(links_list)
  if (nrow(links_all) == 0) return(NULL)
  
  links_all %>%
    mutate(flow_order = row_number())
}

# Inputs:
#   links_all : output of build_flow_links()
#   pal       : named vector of hex colors (names = category names)
# Returns a data.frame (x, y, group, fill_key) of quadrilaterals, or NULL.
build_flow_polygons <- function(links_all, pal,
                                alpha = 0.75, width = 1/12,
                                n_slices = 40, max_total_slices = 8000) {
  if (is.null(links_all) || nrow(links_all) == 0) return(NULL)
  n_links <- nrow(links_all)
  
  # ---- Slice geometry (vectorized) ----
  n  <- max(10L, min(as.integer(n_slices), as.integer(floor(max_total_slices / n_links))))
  li <- rep(seq_len(n_links), each = n)      # link index of each slice
  si <- rep(0:(n - 1), times = n_links)      # slice index within its link
  
  t0 <- si / n
  t1 <- pmin(1, (si + 1) / n + 0.25 / n)     # slight overlap to avoid seams
  ease <- function(t) (1 - cos(pi * t)) / 2  # smooth S-shaped transition
  e0 <- ease(t0)
  e1 <- ease(t1)
  
  xl <- links_all$k0[li] + width / 2         # right edge of the origin stratum
  xr <- links_all$k1[li] - width / 2         # left edge of the destination stratum
  X0 <- xl + (xr - xl) * t0
  X1 <- xl + (xr - xl) * t1
  
  a1 <- links_all$a1[li]; a0 <- links_all$a0[li]
  b1 <- links_all$b1[li]; b0 <- links_all$b0[li]
  top0 <- a1 + (b1 - a1) * e0
  top1 <- a1 + (b1 - a1) * e1
  bot0 <- a0 + (b0 - a0) * e0
  bot1 <- a0 + (b0 - a0) * e1
  
  # ---- Color gradient: origin color -> destination color ----
  rgb_from <- t(grDevices::col2rgb(unname(pal[as.character(links_all$from)])))
  rgb_to   <- t(grDevices::col2rgb(unname(pal[as.character(links_all$to)])))
  tm       <- (si + 0.5) / n                 # position of the slice center
  rgb_mix  <- rgb_from[li, , drop = FALSE] * (1 - tm) + rgb_to[li, , drop = FALSE] * tm
  rgb_out  <- alpha * rgb_mix + (1 - alpha) * 255      # blend with white
  fill_hex <- rgb(rgb_out[, 1], rgb_out[, 2], rgb_out[, 3], maxColorValue = 255)
  
  # ---- One quadrilateral per slice ----
  data.frame(
    x        = as.vector(rbind(X0, X1, X1, X0)),
    y        = as.vector(rbind(top0, top1, bot1, bot0)),
    group    = rep(seq_len(n_links * n), each = 4),
    fill_key = rep(fill_hex, each = 4),
    stringsAsFactors = FALSE
  )
}


# ==============================================================================
# MODULE 1: LULC VISUALIZER (BAR CHARTS)
# ==============================================================================

# ----------------------------- 1.1 User interface -----------------------------
lulcVisualizerUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    sidebarLayout(
      sidebarPanel(
        width = 3,
        uiOutput(ns("dataset_controls")),
        radioButtons(ns("plot_mode"), "Select analysis mode:",
                     choices = c("All Categories (Stacked)" = "all",
                                 "Single Category (Simple Bar)" = "single"),
                     selected = "single"),
        uiOutput(ns("category_control")),
        uiOutput(ns("label_control")),
        hr(),
        radioButtons(ns("view_type"), "Select time display mode:",
                     choices = c("Single Year" = "individual",
                                 "Year Range" = "range",
                                 "Specific Years" = "specific",
                                 "Total Accumulated" = "total"),
                     selected = "total"),
        uiOutput(ns("time_controls")),
        hr(),
        helpText("Hover over the bars to view area in km² and %."),
        hr(),
        h4("Export Plot"),
        sliderInput(ns("export_dpi"), "DPI (Image Quality):",
                    min = 72, max = 1200, value = 300, step = 50),
        downloadButton(ns("download_plot"), "Download Plot")
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("plot_ui"))
      )
    ),
    uiOutput(ns("dev_signature"))
  )
}

# ----------------------------- 1.2 Server logic -------------------------------
lulcVisualizerServer <- function(id, dataset_config, dataset_selection,
                                 session_scope, upload_workspace,
                                 session_resources) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    output$dataset_controls <- renderUI({
      dataset_controls_ui(ns, dataset_selection())
    })
    bind_dataset_controls(input, dataset_selection, session_scope,
                          upload_workspace, session_resources)
    
    output$dev_signature <- renderUI({
      dev_signature(dataset_config())
    })
    
    # ---- 1.2.1 Data loading and validation ----
    data_lulc_raw <- reactive({
      config <- dataset_config()
      area_label <- if (is.null(config$study_area)) "a study area" else config$study_area
      validate(need(!is.null(config$coverage_xlsx),
                    paste("No collection is available for", area_label)))
      validate(need(file.exists(config$coverage_xlsx),
                    paste("Coverage workbook not found:", config$coverage_xlsx)))
      read_result <- tryCatch(
        list(data = read_excel(config$coverage_xlsx), error = NULL),
        error = function(e) list(data = NULL, error = conditionMessage(e))
      )
      validate(need(!is.null(read_result$data),
                    paste("Could not read coverage workbook:", read_result$error)))
      df <- read_result$data
      required_cols <- c("Year", "Category", "Area_KM2", "Percentage")
      missing_cols  <- setdiff(required_cols, names(df))
      validate(need(length(missing_cols) == 0,
                    paste("Missing columns in Excel:", paste(missing_cols, collapse = ", "))))
      if (!"ID" %in% names(df)) df$ID <- NA_character_
      df %>%
        select(all_of(c("Year", "ID", "Category", "Area_KM2", "Percentage"))) %>%
        mutate(Year     = as.numeric(Year),
               Category = as.character(Category),
               ID       = as.character(ID))
    })
    
    # Rows with data only (non-empty category, positive area)
    data_with_values <- reactive({
      data_lulc_raw() %>%
        filter(!is.na(Category), Category != "", !is.na(Year),
               !is.na(Area_KM2), Area_KM2 > 0)
    })
    
    # ---- 1.2.2 Legend table (read directly from the .clr file) ----
    clr_table <- reactive({
      clr_file <- dataset_config()$clr_file
      if (is.null(clr_file) || !file.exists(clr_file)) return(NULL)
      read_clr(clr_file)
    })
    
    # Categories with data only, ordered following the .clr legend
    category_info <- reactive({
      df   <- data_with_values()
      cats <- unique(df$Category)
      ids  <- vapply(cats, function(cn) single_category_id(df$ID[df$Category == cn]),
                     character(1), USE.NAMES = FALSE)
      levs <- order_by_clr(cats, clr_table(), ids)
      data.frame(Category = levs,
                 ID       = ids[match(levs, cats)],
                 stringsAsFactors = FALSE)
    })
    
    category_levels <- reactive({
      category_info()$Category
    })
    
    category_colors <- reactive({
      info <- category_info()
      build_palette(info$Category, clr_table(), ids = info$ID)
    })
    
    # Years with data only
    available_years <- reactive({
      sort(unique(data_with_values()$Year))
    })
    
    # ---- 1.2.3 Dynamic UI controls ----
    output$category_control <- renderUI({
      categories <- category_levels()
      if (length(categories) == 0) {
        return(helpText("No coverage categories are available for this collection."))
      }
      if (input$plot_mode == "single") {
        current_category <- shiny::isolate(input$selected_category)
        selected_category <- if (length(current_category) == 1 &&
                                 !is.na(current_category) &&
                                 current_category %in% categories) {
          current_category
        } else categories[1]
        selectInput(ns("selected_category"), "Select category:",
                    choices = categories, selected = selected_category)
      }
    })
    
    # Data labels are disabled by default
    output$label_control <- renderUI({
      if (input$plot_mode == "single") {
        checkboxInput(ns("show_labels"), "Show data labels (Area km²)", value = FALSE)
      }
    })
    
    output$time_controls <- renderUI({
      years <- available_years()
      if (length(years) == 0) {
        return(helpText("No coverage records are available for this collection."))
      }
      if (input$view_type == "individual") {
        selectInput(ns("single_year"), "Select year:", choices = years, selected = max(years))
      } else if (input$view_type == "range") {
        sliderInput(ns("year_range"), "Select year range:",
                    min = min(years), max = max(years),
                    value = c(min(years), max(years)), step = 1, sep = "")
      } else if (input$view_type == "specific") {
        checkboxGroupInput(ns("specific_years"), "Select specific years:",
                           choices = years, selected = max(years), inline = TRUE)
      }
    })
    
    # ---- 1.2.4 Data filtering and aggregation ----
    filtered_data <- reactive({
      df <- data_with_values()
      if (input$view_type == "individual") {
        req(input$single_year)
        df <- df %>% filter(Year == as.numeric(input$single_year))
      } else if (input$view_type == "range") {
        req(input$year_range)
        df <- df %>% filter(Year >= input$year_range[1] & Year <= input$year_range[2])
      } else if (input$view_type == "specific") {
        req(input$specific_years)
        df <- df %>% filter(Year %in% as.numeric(input$specific_years))
      }
      if (input$plot_mode == "single") {
        req(input$selected_category)
        df <- df %>% filter(Category == input$selected_category)
      }
      df
    })
    
    plot_data <- reactive({
      df <- filtered_data()
      df %>%
        mutate(Category = factor(Category, levels = category_levels()),
               Year     = factor(Year, levels = available_years())) %>%
        group_by(Year, Category) %>%
        summarise(Area_KM2   = sum(Area_KM2, na.rm = TRUE),
                  Percentage = sum(Percentage, na.rm = TRUE), .groups = "drop") %>%
        filter(Area_KM2 > 0)
    })
    
    coverage_focus <- reactiveVal(NULL)
    fade_hex <- function(hex, alpha = 0.24) {
      if (length(hex) == 0 || anyNA(hex) || !nzchar(hex[1])) return(hex)
      grDevices::adjustcolor(hex, alpha.f = alpha)
    }
    
    observeEvent(event_data("plotly_click", source = "coverage_bars"), {
      click <- event_data("plotly_click", source = "coverage_bars")
      if (input$plot_mode != "all" || is.null(click$key) || length(click$key) == 0) return()
      selected <- as.character(click$key[1])
      if (!selected %in% category_levels()) return()
      if (identical(coverage_focus(), selected)) {
        coverage_focus(NULL)
      } else {
        coverage_focus(selected)
      }
    }, ignoreInit = TRUE)
    
    observeEvent(list(input$plot_mode, input$view_type, input$selected_category,
                      input$single_year, input$year_range, input$specific_years,
                      dataset_config()), {
                        coverage_focus(NULL)
                      }, ignoreInit = TRUE)
    
    output$coverage_plot_legend <- renderUI({
      if (!identical(input$plot_mode, "all")) return(NULL)
      df_plot <- plot_data()
      if (nrow(df_plot) == 0) return(NULL)
      
      all_categories <- category_levels()
      present <- all_categories[all_categories %in% as.character(df_plot$Category)]
      palette <- category_colors()
      focused_category <- coverage_focus()
      grid_class <- if (length(present) == 1) {
        "is-single"
      } else if (length(present) == 2) {
        "is-double"
      } else {
        ""
      }
      
      # This static legend shares the Sankey grid layout; clicking it does not hide bars.
      div(
        class = "coverage-plot-legend",
        div(
          class = paste("coverage-plot-legend-grid", grid_class),
          role = "group",
          `aria-label` = "Land cover categories",
          lapply(present, function(category) {
            color <- unname(palette[category])
            if (!length(color) || is.na(color) || !nzchar(color)) color <- "#808080"
            if (!is.null(focused_category) && !identical(focused_category, category)) {
              color <- fade_hex(color)
            }
            div(
              class = "coverage-plot-legend-item",
              span(class = "coverage-plot-legend-swatch",
                   style = paste0("background-color: ", color, ";")),
              span(class = "coverage-plot-legend-label", category)
            )
          })
        )
      )
    })
    
    # ---- 1.2.5 Plot dimensions ----
    plot_height <- reactive({
      n_cat <- if (input$plot_mode == "single") 1 else length(category_levels())
      base_height  <- 280
      per_category <- 24
      as.integer(max(base_height + (n_cat * per_category), 420))
    })
    
    output$plot_ui <- renderUI({
      tagList(
        plotlyOutput(ns("lulc_plot"), width = "100%",
                     height = paste0(plot_height(), "px")),
        uiOutput(ns("coverage_plot_legend"))
      )
    })
    
    # ---- 1.2.6 ggplot construction ----
    # Time label used in titles (the "total" mode spans all years with data)
    time_label <- reactive({
      switch(input$view_type,
             individual = as.character(input$single_year),
             range      = paste0(input$year_range[1], "-", input$year_range[2]),
             specific   = paste(input$specific_years, collapse = ", "),
             total      = {
               yrs <- available_years()
               paste0(min(yrs), "-", max(yrs))
             })
    })
    
    coverage_title <- reactive({
      area_label <- dataset_config()$area_label
      if (input$plot_mode == "single") {
        paste0("Land Use / Land Cover of ", area_label,
               ", change in cover: ", input$selected_category, ", ", time_label())
      } else {
        paste0("Land Use / Land Cover of ", area_label, ", ", time_label())
      }
    })
    
    # rotate_labels = TRUE  : static plot (PNG export), labels shown vertically
    make_bar_plot <- function(rotate_labels = TRUE) {
      df_plot <- plot_data()
      validate(need(nrow(df_plot) > 0, "No data available for the current selection."))
      
      # Legend restricted to categories present in the current selection,
      # in .clr order
      levs_all     <- category_levels()
      levs_present <- levs_all[levs_all %in% as.character(df_plot$Category)]
      col_map      <- category_colors()[levs_present]
      legend_width_key <- paste0("output_", ns("lulc_plot"), "_width")
      legend_width_px <- suppressWarnings(as.numeric(session$clientData[[legend_width_key]]))
      if (!length(legend_width_px) || !is.finite(legend_width_px[1]) ||
          legend_width_px[1] <= 0) {
        legend_width_px <- 960
      } else {
        legend_width_px <- legend_width_px[1]
      }
      # Match the Sankey legend's responsive 3/2/1-column breakpoints.
      legend_ncol <- if (legend_width_px <= 479) {
        1L
      } else if (legend_width_px <= 767) {
        2L
      } else {
        3L
      }
      legend_ncol <- as.integer(min(length(levs_present), legend_ncol))
      focused_category <- coverage_focus()
      if (input$plot_mode == "all" && !is.null(focused_category) &&
          focused_category %in% names(col_map)) {
        other_categories <- setdiff(names(col_map), focused_category)
        if (length(other_categories) > 0) {
          col_map[other_categories] <- fade_hex(col_map[other_categories])
        }
      }
      
      p <- ggplot(df_plot, aes(x = Year, y = Area_KM2, fill = Category,
                               key = Category,
                               text = paste0("<b>Year:</b> ", as.character(Year), "<br>",
                                             "<b>Category:</b> ", Category, "<br>",
                                             "<b>Area:</b> ", fmt_local_number(Area_KM2, 2), " km²<br>",
                                             "<b>Percentage:</b> ", fmt_local_number(Percentage, 2), " %"))) +
        geom_bar(stat = "identity", position = "stack", width = 0.7) +
        theme_minimal() +
        labs(title = coverage_title(), x = "Year", y = "Area (km²)", fill = NULL) +
        scale_fill_manual(values = col_map, breaks = levs_present, limits = levs_present, drop = TRUE) +
        guides(fill = guide_legend(title = NULL, ncol = legend_ncol, byrow = TRUE,
                                   override.aes = list(color = NA))) +
        scale_y_continuous(
          breaks = function(x) pretty(x, n = 10),
          labels = scales::label_number(big.mark = " ", decimal.mark = ",")
        ) +
        theme(plot.title = element_text(face = "bold", hjust = 0.5),
              axis.text.x = element_text(angle = 90, hjust = 1),
              panel.grid.major.x = element_blank(),
              legend.position = "bottom",
              legend.direction = "horizontal",
              legend.justification = "center",
              legend.box.just = "center",
              legend.key = element_rect(fill = NA, color = NA),
              legend.key.size = unit(0.35, "cm"),
              legend.key.width = unit(0.35, "cm"),
              legend.key.height = unit(0.35, "cm"),
              legend.spacing.x = unit(0, "pt"),
              legend.spacing.y = unit(0, "pt"),
              legend.margin = margin(0),
              legend.box.margin = margin(0))
      
      if (input$plot_mode == "single" && isTRUE(input$show_labels)) {
        label_category <- as.character(df_plot$Category[1])
        label_hex <- unname(col_map[label_category])
        if (!length(label_hex) || is.na(label_hex) || !nzchar(label_hex)) label_hex <- "#111111"
        label_rgb <- grDevices::col2rgb(label_hex)
        label_luminance <- 0.299 * label_rgb[1, 1] + 0.587 * label_rgb[2, 1] +
          0.114 * label_rgb[3, 1]
        label_color <- if (label_luminance > 145) "#111111" else "#FFFFFF"
        p <- p + geom_text(aes(y = Area_KM2 / 2,
                               label = fmt_local_number(Area_KM2, 1)),
                           angle = if (rotate_labels) 270 else 0,
                           vjust = 0.5, hjust = 0.5,
                           size = 3.5, color = label_color)
      }
      p
    }
    
    base_ggplot <- reactive({ make_bar_plot(rotate_labels = TRUE) })   # export
    plotly_ggplot <- reactive({
      make_bar_plot(rotate_labels = FALSE) +
        guides(fill = "none") + theme(legend.position = "none")
    })
    
    # ---- 1.2.7 Interactive rendering (plotly) ----
    # Plot height is passed to the plotly constructors rather than layout().
    output$lulc_plot <- renderPlotly({
      h <- plot_height()
      if (input$plot_mode == "single") {
        df_plot <- plot_data()
        validate(need(nrow(df_plot) > 0, "No data available for the current selection."))
        label_category <- as.character(df_plot$Category[1])
        bar_color <- unname(category_colors()[label_category])
        if (!length(bar_color) || is.na(bar_color) || !nzchar(bar_color)) bar_color <- "#808080"
        bar_rgb <- grDevices::col2rgb(bar_color)
        bar_luminance <- 0.299 * bar_rgb[1, 1] + 0.587 * bar_rgb[2, 1] +
          0.114 * bar_rgb[3, 1]
        label_color <- if (bar_luminance > 145) "#111111" else "#FFFFFF"
        year_order <- unique(as.character(df_plot$Year))
        labels_enabled <- isTRUE(input$show_labels)
        df_plot$label_text <- if (labels_enabled) {
          fmt_local_number(df_plot$Area_KM2, 1)
        } else ""
        y_breaks <- pretty(c(0, max(df_plot$Area_KM2, na.rm = TRUE)), n = 10)
        y_break_labels <- fmt_local_number(y_breaks, 2)
        
        plot_ly(
          data = df_plot, source = "coverage_bars", x = ~Year, y = ~Area_KM2,
          type = "bar", height = h,
          key = ~Category,
          name = label_category, marker = list(color = bar_color),
          text = ~label_text,
          textposition = "inside", textangle = -90,
          insidetextanchor = "middle", constraintext = "inside",
          insidetextfont = list(size = 14, color = label_color),
          hovertext = ~paste0("<b>Year:</b> ", as.character(Year), "<br>",
                              "<b>Category:</b> ", as.character(Category), "<br>",
                              "<b>Area:</b> ", fmt_local_number(Area_KM2, 2), " km²<br>",
                              "<b>Percentage:</b> ", fmt_local_number(Percentage, 2), " %"),
          hoverinfo = "text", showlegend = TRUE
        ) %>%
          event_register("plotly_click") %>%
          layout(title = list(text = paste0("<b>", htmltools::htmlEscape(coverage_title()), "</b>"),
                              x = 0.5, xanchor = "center", y = 0.98, yanchor = "top",
                              font = list(size = 16)),
                 xaxis = list(title = "Year", type = "category",
                              categoryorder = "array", categoryarray = year_order,
                              tickangle = -90, tickfont = list(size = 11, color = "#000000"),
                              showgrid = FALSE),
                 yaxis = list(title = "Area (km²)", rangemode = "tozero",
                              tickmode = "array", tickvals = y_breaks,
                              ticktext = y_break_labels,
                              tickfont = list(size = 11, color = "#000000"),
                              gridcolor = "#E5E5E5", zerolinecolor = "#D0D0D0"),
                 barmode = "stack", showlegend = TRUE,
                 legend = list(orientation = "v", x = 0.5, xanchor = "center",
                               y = -0.25, yanchor = "top", itemclick = FALSE,
                               itemdoubleclick = FALSE, tracegroupgap = 0,
                               font = list(size = 12)),
                 hoverlabel = list(bgcolor = "white"),
                 margin = list(r = 40, l = 60, t = 70, b = 140),
                 plot_bgcolor = "white", paper_bgcolor = "white",
                 autosize = TRUE)
      } else {
        ggplotly(plotly_ggplot(), tooltip = "text", height = h,
                 source = "coverage_bars") %>%
          event_register("plotly_click") %>%
          layout(showlegend = FALSE,
                 hoverlabel = list(bgcolor = "white"),
                 margin = list(r = 40, l = 60, t = 70, b = 115))
      }
    })
    
    # ---- 1.2.8 Plot export ----
    output$download_plot <- downloadHandler(
      filename = function() {
        base_name <- paste0("LULC_", safe_file_component(dataset_config()$study_area))
        if (input$plot_mode == "single") {
          clean_cat <- gsub("[^A-Za-z0-9]", "_", input$selected_category)
          base_name <- paste0(base_name, "_Cat_", clean_cat)
        } else {
          base_name <- paste0(base_name, "_All_Categories")
        }
        if (input$view_type == "individual") {
          base_name <- paste0(base_name, "_Year_", input$single_year)
        } else if (input$view_type == "range") {
          base_name <- paste0(base_name, "_Years_", input$year_range[1], "-", input$year_range[2])
        } else if (input$view_type == "specific") {
          base_name <- paste0(base_name, "_SpecificYears")
        } else if (input$view_type == "total") {
          base_name <- paste0(base_name, "_Total")
        }
        paste0(base_name, ".png")
      },
      content = function(file) {
        p <- add_dataset_footer(base_ggplot(), dataset_config())
        h_inches <- max(6, plot_height() / 80)
        w_inches <- 10
        suppressWarnings(
          ggsave(filename = file, plot = p, device = "png",
                 width = w_inches, height = h_inches,
                 dpi = input$export_dpi, bg = "white")
        )
      }
    )
  })
}


# ==============================================================================
# MODULE 2: LULC TRANSITIONS (ALLUVIAL / SANKEY DIAGRAM)
# ==============================================================================

# ----------------------------- 2.1 User interface -----------------------------
lulcTransitionsUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    sidebarLayout(
      sidebarPanel(
        width = 3,
        uiOutput(ns("dataset_controls")),
        radioButtons(ns("plot_type"), "Plot Type:",
                     choices = c("Single Transition" = "single",
                                 "Consecutive Transitions" = "consecutive")),
        uiOutput(ns("year_controls")),
        hr(),
        checkboxInput(ns("show_labels"), "Show labels (LULC, km², %)", value = FALSE),
        radioButtons(ns("focus_direction"), "When selecting a coverage:",
                     choices = c("Incoming and outgoing" = "both",
                                 "Incoming flows" = "incoming",
                                 "Outgoing flows" = "outgoing"),
                     selected = "both"),
        hr(),
        sliderInput(ns("plot_height"), "Diagram Height (px):",
                    min = 400, max = 10000, value = 500, step = 50),
        hr(),
        actionButton(ns("reset_click"), "Show All Flows", class = "btn-primary"),
        hr(),
        helpText("Instructions:", style = "font-weight: bold;"),
        helpText("Click a coverage in the legend to focus its incoming, outgoing,
                 or both flows. Click a vertical segment to isolate its paths.
                 Click 'Show All Flows' to reset the focus."),
        hr(),
        h4("Export PNG"),
        sliderInput(ns("export_dpi"), "DPI:", min = 72, max = 1200, value = 300, step = 1),
        uiOutput(ns("export_resolution_note")),
        downloadButton(ns("download_plot"), "Download PNG")
      ),
      mainPanel(
        width = 9,
        div(style = "position: relative;",
            plotOutput(ns("sankey_plot"),
                       click = ns("plot_click"),
                       hover = hoverOpts(id = ns("plot_hover"), delay = 100, delayType = "debounce"),
                       height = "auto"),
            uiOutput(ns("hover_info"))
        ),
        uiOutput(ns("coverage_legend")),
        div(class = "sankey-table-scroll",
            tableOutput(ns("sankey_data_table")))
      )
    ),
    tags$script(HTML("(function() {
      if (window.__shunySankeyLegendHandler) return;
      window.__shunySankeyLegendHandler = true;
      document.addEventListener('click', function(event) {
        var target = event.target;
        if (!target || typeof target.closest !== 'function') return;
        var button = target.closest('.sankey-legend-item');
        if (!button || !window.Shiny) return;
        Shiny.setInputValue(button.getAttribute('data-input'),
          button.getAttribute('data-category'), {priority: 'event'});
      });
    })();")),
    uiOutput(ns("dev_signature"))
  )
}

# ----------------------------- 2.2 Server logic -------------------------------
lulcTransitionsServer <- function(id, dataset_config, dataset_selection,
                                  session_scope, upload_workspace,
                                  session_resources) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    output$dataset_controls <- renderUI({
      dataset_controls_ui(ns, dataset_selection())
    })
    bind_dataset_controls(input, dataset_selection, session_scope,
                          upload_workspace, session_resources)
    
    output$dev_signature <- renderUI({
      dev_signature(dataset_config())
    })
    
    # ---- 2.2.1 Data loading and validation ----
    # Only rows with valid categories and positive area are retained.
    raw_data <- reactive({
      config <- dataset_config()
      area_label <- if (is.null(config$study_area)) "a study area" else config$study_area
      validate(need(!is.null(config$transitions_xlsx),
                    paste("No collection is available for", area_label)))
      validate(need(file.exists(config$transitions_xlsx),
                    paste("Transition workbook not found:", config$transitions_xlsx)))
      read_result <- tryCatch(
        list(data = read_excel(config$transitions_xlsx), error = NULL),
        error = function(e) list(data = NULL, error = conditionMessage(e))
      )
      validate(need(!is.null(read_result$data),
                    paste("Could not read transition workbook:", read_result$error)))
      df <- read_result$data
      required_cols <- c("Transition_Period", "Category_Y1", "Category_Y2", "Area_KM2")
      missing_cols  <- setdiff(required_cols, names(df))
      validate(need(length(missing_cols) == 0,
                    paste("Missing columns in Excel:", paste(missing_cols, collapse = ", "))))
      if (!"ID_Y1" %in% names(df)) df$ID_Y1 <- NA_character_
      if (!"ID_Y2" %in% names(df)) df$ID_Y2 <- NA_character_
      df %>%
        mutate(Transition_Period = as.character(Transition_Period),
               Category_Y1       = as.character(Category_Y1),
               Category_Y2       = as.character(Category_Y2),
               ID_Y1             = as.character(ID_Y1),
               ID_Y2             = as.character(ID_Y2)) %>%
        filter(!is.na(Transition_Period),
               !is.na(Category_Y1), Category_Y1 != "",
               !is.na(Category_Y2), Category_Y2 != "",
               !is.na(Area_KM2), Area_KM2 > 0)
    })
    
    available_transitions <- reactive({
      sort(unique(raw_data()$Transition_Period))
    })
    
    # Length (in years) of each available transition
    transition_span <- function(x) {
      vapply(x, function(s) {
        nums <- as.numeric(regmatches(s, gregexpr("\\d{4}", s))[[1]])
        if (length(nums) >= 2) nums[2] - nums[1] else NA_real_
      }, numeric(1), USE.NAMES = FALSE)
    }
    
    # Intervals (in years) that actually exist among the available transitions
    available_intervals <- reactive({
      spans <- transition_span(available_transitions())
      sort(unique(spans[!is.na(spans)]))
    })
    
    # ---- 2.2.2 Category order and palette (read directly from the .clr file) ----
    clr_table <- reactive({
      clr_file <- dataset_config()$clr_file
      if (is.null(clr_file) || !file.exists(clr_file)) return(NULL)
      read_clr(clr_file)
    })
    
    # Categories present in the data only, ordered following the .clr legend
    transition_category_info <- reactive({
      df <- raw_data()
      pairs <- bind_rows(
        data.frame(Category = df$Category_Y1, ID = df$ID_Y1),
        data.frame(Category = df$Category_Y2, ID = df$ID_Y2)
      ) %>%
        filter(!is.na(Category), Category != "") %>%
        group_by(Category) %>%
        summarise(ID = single_category_id(ID), .groups = "drop")
      if (nrow(pairs) == 0) return(pairs)
      pairs$ID <- as.character(pairs$ID)
      ordered_categories <- order_by_clr(pairs$Category, clr_table(), pairs$ID)
      pairs[match(ordered_categories, pairs$Category), , drop = FALSE]
    })
    
    category_order <- reactive({
      transition_category_info()$Category
    })
    
    strict_palette <- reactive({
      info <- transition_category_info()
      build_palette(info$Category, clr_table(), ids = info$ID)
    })
    
    # ---- 2.2.3 Dynamic UI controls ----
    output$year_controls <- renderUI({
      trans <- available_transitions()
      if (length(trans) == 0) {
        return(helpText("No transition records are available for this collection."))
      }
      if (input$plot_type == "single") {
        selectInput(ns("single_trans"), "Select Transition:", choices = trans)
      } else {
        spans <- available_intervals()
        if (length(spans) == 0) {
          return(helpText("No valid transition periods were found in the data."))
        }
        interval_choices <- setNames(spans, ifelse(spans == 1,
                                                   paste(spans, "Year"),
                                                   paste(spans, "Years")))
        tagList(
          selectInput(ns("interval_type"), "Select Interval:",
                      choices = interval_choices),
          uiOutput(ns("consecutive_checkboxes"))
        )
      }
    })
    
    output$consecutive_checkboxes <- renderUI({
      req(input$interval_type)
      trans <- available_transitions()
      valid_trans <- trans[!is.na(transition_span(trans)) &
                             transition_span(trans) == as.numeric(input$interval_type)]
      checkboxGroupInput(ns("selected_consecutive"),
                         "Select Transitions to concatenate:",
                         choices = valid_trans,
                         selected = character(0))
    })
    
    selected_transitions <- reactive({
      req(available_transitions())
      if (input$plot_type == "single") {
        req(input$single_trans)
        input$single_trans
      } else {
        req(input$selected_consecutive)
        sort(input$selected_consecutive)
      }
    })
    
    # ---- 2.2.4 Alluvial data construction (LODES format) ----
    # For consecutive transitions, flows are propagated through the Markov-type
    # transition probabilities of each subsequent period.
    build_lodes <- function(df_raw, all_transitions, cat_levels) {
      n_trans <- length(all_transitions)
      df_agg <- df_raw %>%
        filter(Transition_Period %in% all_transitions) %>%
        group_by(Transition_Period, Category_Y1, Category_Y2) %>%
        summarise(Area_KM2 = sum(Area_KM2, na.rm = TRUE), .groups = "drop") %>%
        filter(Area_KM2 > 0)
      
      # First transition: initial flows
      paths <- df_agg %>%
        filter(Transition_Period == all_transitions[1]) %>%
        transmute(step_1 = Category_Y1,
                  step_2 = Category_Y2,
                  Area = Area_KM2,
                  path_key = paste0(Category_Y1, ">>", Category_Y2))
      
      # Subsequent transitions: propagate flows using transition probabilities
      if (n_trans > 1) {
        for (i in seq(2, n_trans)) {
          prev_col <- paste0("step_", i)
          next_col <- paste0("step_", i + 1L)
          probs_i <- df_agg %>%
            filter(Transition_Period == all_transitions[i]) %>%
            group_by(Category_Y1) %>%
            mutate(prob = Area_KM2 / sum(Area_KM2)) %>%
            ungroup() %>%
            select(Category_Y1, Category_Y2, prob)
          paths <- paths %>%
            left_join(probs_i, by = setNames("Category_Y1", prev_col), relationship = "many-to-many") %>%
            mutate(Area = Area * replace_na(prob, 0),
                   path_key = paste0(path_key, ">>", replace_na(Category_Y2, "NA"))) %>%
            rename(!!next_col := Category_Y2) %>%
            select(-prob) %>%
            filter(!is.na(Area), Area > 0)
        }
      }
      
      paths <- paths %>%
        select(-path_key) %>%
        mutate(alluvium_id = as.character(row_number()))
      
      # Wide -> long (LODES) format
      paths %>%
        mutate(Origin_Category = step_1) %>%
        pivot_longer(cols = starts_with("step_"),
                     names_to = "step_col",
                     values_to = "Category") %>%
        mutate(x = as.integer(sub("step_", "", step_col)),
               Category        = factor(Category, levels = cat_levels),
               Origin_Category = factor(Origin_Category, levels = cat_levels)) %>%
        rename(Area_KM2 = Area) %>%
        select(alluvium_id, x, Category, Origin_Category, Area_KM2)
    }
    
    # ---- 2.2.5 Interaction state (clicked stratum) ----
    clicked_category <- reactiveVal(NULL)
    clicked_stage    <- reactiveVal(NULL)
    legend_focus_category <- reactiveVal(NULL)
    reset_focus_direction <- function() {
      updateRadioButtons(session, "focus_direction", selected = "both")
    }
    
    # Reset the isolation whenever the selected transitions change
    observeEvent(selected_transitions(), {
      clicked_category(NULL)
      clicked_stage(NULL)
      legend_focus_category(NULL)
      reset_focus_direction()
    }, ignoreInit = TRUE)
    
    observeEvent(dataset_config(), {
      clicked_category(NULL)
      clicked_stage(NULL)
      legend_focus_category(NULL)
      reset_focus_direction()
    }, ignoreInit = TRUE)
    
    observeEvent(input$legend_category_click, {
      selected_class <- as.character(input$legend_category_click)
      if (length(selected_class) != 1 || is.na(selected_class) || selected_class == "") return()
      if (!selected_class %in% category_order()) return()
      if (identical(legend_focus_category(), selected_class)) {
        legend_focus_category(NULL)
      } else {
        legend_focus_category(selected_class)
        clicked_category(NULL)
        clicked_stage(NULL)
      }
    }, ignoreInit = TRUE)
    
    # Keep the complete paths separate from the visible subset for
    # focus-independent global references.
    base_lodes_data <- reactive({
      req(selected_transitions(), raw_data())
      lodes <- build_lodes(raw_data(), selected_transitions(), category_order())
      if (is.null(lodes) || nrow(lodes) == 0) return(NULL)
      lodes
    })
    
    lodes_data <- reactive({
      lodes <- base_lodes_data()
      if (is.null(lodes) || nrow(lodes) == 0) return(NULL)
      
      # Isolate flows passing through the clicked stratum
      if (!is.null(clicked_category()) && !is.null(clicked_stage())) {
        ids_to_keep <- lodes %>%
          filter(x == clicked_stage(), Category == clicked_category()) %>%
          pull(alluvium_id)
        lodes <- lodes %>% filter(alluvium_id %in% ids_to_keep)
      } else if (!is.null(legend_focus_category())) {
        stage_min <- min(lodes$x)
        stage_max <- max(lodes$x)
        direction <- input$focus_direction
        if (is.null(direction) || !direction %in% c("both", "incoming", "outgoing")) {
          direction <- "both"
        }
        focus_rows <- lodes %>% filter(Category == legend_focus_category())
        if (direction == "incoming") focus_rows <- focus_rows %>% filter(x > stage_min)
        if (direction == "outgoing") focus_rows <- focus_rows %>% filter(x < stage_max)
        ids_to_keep <- unique(focus_rows$alluvium_id)
        lodes <- lodes %>% filter(alluvium_id %in% ids_to_keep)
      }
      if (nrow(lodes) == 0) return(NULL)
      lodes
    })
    
    # Cache the exact strata, links, and gradient slices used by the renderer.
    # Hover inspection can then identify a concrete transition without
    # rebuilding thousands of polygon slices on every cursor movement.
    sankey_geometry <- reactive({
      lodes <- lodes_data()
      if (is.null(lodes) || nrow(lodes) == 0) return(NULL)
      strata <- stack_strata(lodes)
      links <- build_flow_links(lodes, strata)
      flows <- build_flow_polygons(
        links, strict_palette(),
        alpha = SANKEY_CONFIG$flow_alpha,
        width = SANKEY_CONFIG$stratum_width,
        n_slices = SANKEY_CONFIG$gradient_slices,
        max_total_slices = SANKEY_CONFIG$max_total_slices
      )
      list(strata = strata, links = links, flows = flows)
    })
    
    # Full-state strata provide global references independent of the current
    # legend/bar focus. Visible flow details come from sankey_geometry().
    base_sankey_stats <- reactive({
      lodes <- base_lodes_data()
      if (is.null(lodes) || nrow(lodes) == 0) return(NULL)
      list(strata = stack_strata(lodes))
    })
    
    output$coverage_legend <- renderUI({
      lodes <- lodes_data()
      if (is.null(lodes) || nrow(lodes) == 0) {
        return(NULL)
      }
      
      present <- unique(as.character(lodes$Category))
      cats <- category_order()[category_order() %in% present]
      palette <- strict_palette()
      selected <- legend_focus_category()
      grid_class <- if (length(cats) == 1) "is-single" else if (length(cats) == 2) "is-double" else ""
      
      div(
        class = "sankey-legend",
        div(
          class = paste("sankey-legend-grid", grid_class),
          role = "group",
          `aria-label` = "Select a coverage to focus its flows",
          lapply(cats, function(cat) {
            color <- unname(palette[cat])
            if (!length(color) || is.na(color) || !nzchar(color)) color <- "#808080"
            is_selected <- identical(selected, cat)
            tags$button(
              type = "button",
              class = paste("sankey-legend-item", if (is_selected) "is-selected" else ""),
              `data-input` = ns("legend_category_click"),
              `data-category` = cat,
              `aria-pressed` = if (is_selected) "true" else "false",
              title = paste("Focus", cat),
              tags$span(class = "sankey-legend-swatch",
                        style = paste0("background-color: ", color, ";")),
              tags$span(class = "sankey-legend-label", cat)
            )
          })
        )
      )
    })
    
    # ---- 2.2.6 Adaptive in-stratum labels (LULC | km² | %) ----
    labels_data <- reactive({
      lodes <- lodes_data()
      req(!is.null(lodes), nrow(lodes) > 0)
      strata <- stack_strata(lodes)
      
      max_total <- max(strata$y_end, na.rm = TRUE)
      if (!is.finite(max_total) || max_total <= 0) max_total <- 1
      y_top <- max_total
      
      height_px <- suppressWarnings(as.numeric(input$plot_height))
      if (!length(height_px) || !is.finite(height_px[1]) || height_px[1] <= 0) {
        height_px <- 500
      } else {
        height_px <- height_px[1]
      }
      width_key <- paste0("output_", ns("sankey_plot"), "_width")
      width_px <- suppressWarnings(as.numeric(session$clientData[[width_key]]))
      if (!length(width_px) || !is.finite(width_px[1]) || width_px[1] <= 0) {
        width_px <- 1000
      } else {
        width_px <- width_px[1]
      }
      
      n_stages <- length(unique(lodes$x))
      panel_height_px <- height_px * 0.82
      panel_width_px <- width_px * 0.82
      stratum_width_px <- panel_width_px * SANKEY_CONFIG$stratum_width /
        max(1, n_stages - 1)
      node_height_px <- panel_height_px * strata$Area_KM2 / y_top
      
      full_label <- paste0(as.character(strata$Category), " | ",
                           fmt_area(strata$Area_KM2), " km² | ",
                           fmt_local_number(strata$Percentage, 1), " %")
      value_label <- paste0(fmt_area(strata$Area_KM2), " km² | ",
                            fmt_local_number(strata$Percentage, 1), " %")
      percent_label <- paste0(fmt_local_number(strata$Percentage, 1), " %")
      font_px <- SANKEY_CONFIG$label_font_size * 96 / 25.4
      text_width_px <- function(x) nchar(x, type = "width") * font_px * 0.54 + 6
      enough_width <- stratum_width_px >= font_px * 1.05
      show_full <- enough_width & node_height_px >= text_width_px(full_label)
      show_value <- enough_width & node_height_px >= text_width_px(value_label)
      show_percent <- enough_width & node_height_px >= text_width_px(percent_label)
      label_str <- ifelse(show_full, full_label,
                          ifelse(show_value, value_label,
                                 ifelse(show_percent, percent_label, "")))
      
      label_hex <- unname(strict_palette()[as.character(strata$Category)])
      label_hex[is.na(label_hex)] <- "#808080"
      label_rgb <- t(grDevices::col2rgb(label_hex))
      label_luminance <- 0.299 * label_rgb[, 1] + 0.587 * label_rgb[, 2] + 0.114 * label_rgb[, 3]
      strata %>%
        mutate(label_str = label_str,
               label_color = ifelse(label_luminance > 145, "#111111", "#FFFFFF"))
    })
    
    # ---- 2.2.7 Click handling (isolate a stratum) ----
    observeEvent(input$plot_click, {
      req(input$plot_click, lodes_data())
      x_click <- round(input$plot_click$x)
      y_click <- input$plot_click$y
      valid_stages <- sort(unique(lodes_data()$x))
      if (!(x_click %in% valid_stages)) return()
      
      stage_data <- lodes_data() %>%
        filter(x == x_click) %>%
        group_by(Category) %>%
        summarise(Area_KM2 = sum(Area_KM2), .groups = "drop") %>%
        arrange(desc(as.integer(Category))) %>%
        mutate(y_end = cumsum(Area_KM2),
               y_start = lag(y_end, default = 0))
      
      clicked_row <- stage_data %>%
        filter(y_click >= y_start, y_click <= y_end)
      if (nrow(clicked_row) == 1) {
        legend_focus_category(NULL)
        clicked_category(as.character(clicked_row$Category))
        clicked_stage(x_click)
        reset_focus_direction()
      }
    })
    
    observeEvent(input$reset_click, {
      clicked_category(NULL)
      clicked_stage(NULL)
      legend_focus_category(NULL)
      reset_focus_direction()
    })
    
    # ---- 2.2.8 Hover tooltip ----
    output$hover_info <- renderUI({
      hover <- input$plot_hover
      req(hover, sankey_geometry())
      if (is.null(hover$x) || is.null(hover$y) ||
          !is.finite(hover$x) || !is.finite(hover$y)) return(NULL)
      if (is.null(hover$coords_css) || is.null(hover$coords_css$x) ||
          is.null(hover$coords_css$y)) return(NULL)
      
      geometry <- sankey_geometry()
      x_val <- as.numeric(hover$x)
      y_val <- as.numeric(hover$y)
      w <- SANKEY_CONFIG$stratum_width
      width_key <- paste0("output_", ns("sankey_plot"), "_width")
      output_width <- suppressWarnings(as.numeric(session$clientData[[width_key]]))
      if (!length(output_width) || !is.finite(output_width[1]) || output_width[1] <= 0) {
        output_width <- NA_real_
      } else {
        output_width <- output_width[1]
      }
      height_key <- paste0("output_", ns("sankey_plot"), "_height")
      output_height <- suppressWarnings(as.numeric(session$clientData[[height_key]]))
      if (!length(output_height) || !is.finite(output_height[1]) || output_height[1] <= 0) {
        output_height <- suppressWarnings(as.numeric(input$plot_height))
      }
      if (!length(output_height) || !is.finite(output_height[1]) || output_height[1] <= 0) {
        output_height <- 500
      } else {
        output_height <- output_height[1]
      }
      hover_y_css <- suppressWarnings(as.numeric(hover$coords_css$y))
      if (!length(hover_y_css) || !is.finite(hover_y_css[1])) {
        hover_y_css <- output_height / 2
      } else {
        hover_y_css <- hover_y_css[1]
      }
      tooltip_style <- function(direction = "right") {
        horizontal_position <- if (identical(direction, "left")) {
          right_px <- if (is.finite(output_width)) {
            max(8, output_width - hover$coords_css$x + 15)
          } else 8
          paste0("right: ", right_px, "px;")
        } else {
          paste0("left: ", hover$coords_css$x + 15, "px;")
        }
        opens_upward <- hover_y_css >= output_height / 2
        vertical_position <- if (opens_upward) {
          paste0("bottom: ", max(8, output_height - hover_y_css + 15), "px;")
        } else {
          paste0("top: ", hover_y_css + 15, "px;")
        }
        paste0(
          "position: absolute; z-index: 1000; background: rgba(255, 255, 255, 0.97); ",
          "padding: 9px 11px; border: 1px solid #aaa; border-radius: 4px; ",
          "pointer-events: none; font-size: 12px; ", horizontal_position, " ", vertical_position,
          "box-shadow: 2px 2px 5px rgba(0,0,0,0.15); ",
          "width: max-content; max-width: 440px; ",
          "white-space: normal; line-height: 1.4; box-sizing: border-box;"
        )
      }
      
      transitions <- as.character(selected_transitions())
      years_in_transitions <- as.numeric(unlist(regmatches(
        transitions, gregexpr("\\d{4}", transitions)
      )))
      stage_years <- sort(unique(years_in_transitions[is.finite(years_in_transitions)]))
      transition_year_pairs <- lapply(transitions, function(transition) {
        years <- suppressWarnings(as.numeric(regmatches(
          transition, gregexpr("\\d{4}", transition)
        )[[1]]))
        years <- years[is.finite(years)]
        if (length(years) >= 2) years[1:2] else c(NA_real_, NA_real_)
      })
      year_for_stage <- function(stage) {
        stage_index <- suppressWarnings(as.integer(stage))
        if (length(stage_index) == 1 && !is.na(stage_index) &&
            stage_index >= 1 && stage_index <= length(stage_years)) {
          as.character(stage_years[stage_index])
        } else {
          paste0("Stage ", stage)
        }
      }
      transition_start_year <- function(index) {
        transition_index <- suppressWarnings(as.integer(index))
        if (length(transition_index) == 1 && !is.na(transition_index) &&
            transition_index >= 1 && transition_index <= length(transition_year_pairs) &&
            is.finite(transition_year_pairs[[transition_index]][1])) {
          as.character(transition_year_pairs[[transition_index]][1])
        } else {
          year_for_stage(index)
        }
      }
      transition_end_year <- function(index) {
        transition_index <- suppressWarnings(as.integer(index))
        if (length(transition_index) == 1 && !is.na(transition_index) &&
            transition_index >= 1 && transition_index <= length(transition_year_pairs) &&
            is.finite(transition_year_pairs[[transition_index]][2])) {
          as.character(transition_year_pairs[[transition_index]][2])
        } else {
          year_for_stage(as.numeric(index) + 1)
        }
      }
      share_of <- function(value, total) {
        if (!is.finite(total) || total <= 0) return(NA_real_)
        value / total * 100
      }
      period_description <- function(index) {
        i <- suppressWarnings(as.integer(index))
        if (length(i) == 1 && !is.na(i) && i >= 1 && i <= length(transitions)) {
          transitions[i]
        } else {
          paste0("Stage ", index)
        }
      }
      full_stats <- base_sankey_stats()
      if (is.null(full_stats) || is.null(full_stats$strata)) return(NULL)
      full_strata <- full_stats$strata
      first_stage <- min(full_strata$x)
      initial_total <- sum(full_strata$Area_KM2[full_strata$x == first_stage], na.rm = TRUE)
      full_area_for <- function(stage, category) {
        rows <- full_strata %>%
          filter(x == stage, as.character(Category) == category)
        if (nrow(rows) == 0) 0 else sum(rows$Area_KM2, na.rm = TRUE)
      }
      diagram_area_for <- function(stage, category) {
        rows <- geometry$strata %>%
          filter(x == stage, as.character(Category) == category)
        if (nrow(rows) == 0) 0 else sum(rows$Area_KM2, na.rm = TRUE)
      }
      diagram_total_for <- function(stage) {
        rows <- geometry$strata %>% filter(x == stage)
        if (nrow(rows) == 0) 0 else sum(rows$Area_KM2, na.rm = TRUE)
      }
      
      # Keep the existing category tooltip only when the pointer is actually
      # over a stratum bar, rather than rounding nearby flow positions to a bar.
      bar_hit <- geometry$strata %>%
        filter(x_val >= x - w / 2, x_val <= x + w / 2,
               y_val >= y_start, y_val <= y_end)
      if (nrow(bar_hit) > 0) {
        row <- bar_hit[nrow(bar_hit), , drop = FALSE]
        category <- as.character(row$Category)
        stage <- as.numeric(row$x)
        is_initial <- stage == first_stage
        direction <- if (is_initial) "right" else "left"
        bar_area_global_percent <- share_of(row$Area_KM2, initial_total)
        bar_area_diagram_percent <- share_of(row$Area_KM2, diagram_total_for(stage))
        heading <- strong(paste0(category, ", ", year_for_stage(stage)))
        area_line <- paste0(
          fmt_sankey_area(row$Area_KM2), " (",
          fmt_sankey_percent(bar_area_global_percent), " of global) (",
          fmt_sankey_percent(bar_area_diagram_percent), " of diagram)"
        )
        detail_lines <- list(heading, br(), area_line)
        
        if (!is_initial) {
          global_change <- full_area_for(stage, category) -
            full_area_for(first_stage, category)
          global_change_pct <- share_of(global_change, initial_total)
          detail_lines <- c(
            detail_lines,
            list(br(), paste0("Net change: ", fmt_sankey_signed_area(global_change),
                              " (", fmt_sankey_signed_percent(global_change_pct),
                              " of global)"))
          )
          
          previous_stage_area <- full_area_for(stage - 1, category)
          if (previous_stage_area > 0) {
            same_coverage_change <- full_area_for(stage, category) - previous_stage_area
            same_coverage_change_pct <- same_coverage_change / previous_stage_area * 100
            detail_lines <- c(
              detail_lines,
              list(br(), strong("Same-coverage comparison"), br(),
                   paste0(fmt_sankey_signed_area(same_coverage_change), " (",
                          fmt_sankey_signed_percent(same_coverage_change_pct),
                          " of previous coverage)"))
            )
          }
        }
        
        incoming <- if (is.null(geometry$links)) {
          data.frame()
        } else {
          geometry$links %>%
            filter(k1 == stage, as.character(to) == category) %>%
            arrange(desc(Area), as.character(from))
        }
        outgoing <- if (is.null(geometry$links)) {
          data.frame()
        } else {
          geometry$links %>%
            filter(k0 == stage, as.character(from) == category) %>%
            arrange(desc(Area), as.character(to))
        }
        
        incoming_maintenance <- if (nrow(incoming) > 0) {
          incoming %>% filter(as.character(from) == category)
        } else data.frame()
        outgoing_maintenance <- if (nrow(outgoing) > 0) {
          outgoing %>% filter(as.character(to) == category)
        } else data.frame()
        maintenance_line <- function(area, same_coverage_area, label) {
          if (!is.finite(area) || area <= 0 || same_coverage_area <= 0) return(NULL)
          paste0(label, ": ", fmt_sankey_area(area), " (",
                 fmt_sankey_percent(share_of(area, same_coverage_area)),
                 " of same coverage) (",
                 fmt_sankey_percent(share_of(area, initial_total)), " of global)")
        }
        
        if (nrow(incoming_maintenance) > 0) {
          maintenance_in <- sum(incoming_maintenance$Area, na.rm = TRUE)
          in_line <- maintenance_line(
            maintenance_in, diagram_area_for(stage - 1, category), "Maintenance in"
          )
          if (!is.null(in_line)) detail_lines <- c(detail_lines, list(br(), in_line))
        }
        if (nrow(outgoing_maintenance) > 0) {
          maintenance_out <- sum(outgoing_maintenance$Area, na.rm = TRUE)
          out_line <- maintenance_line(
            maintenance_out, diagram_area_for(stage, category), "Maintenance out"
          )
          if (!is.null(out_line)) detail_lines <- c(detail_lines, list(br(), out_line))
        }
        
        losses <- if (nrow(outgoing) > 0) {
          outgoing %>% filter(as.character(to) != category)
        } else data.frame()
        if (nrow(losses) > 0) {
          loss_total <- sum(losses$Area, na.rm = TRUE)
          coverage_area <- diagram_area_for(stage, category)
          loss_lines <- lapply(seq_len(nrow(losses)), function(i) {
            flow <- losses[i, , drop = FALSE]
            destination <- as.character(flow$to)
            tags$div(
              paste0(fmt_sankey_signed_area(-flow$Area), " (",
                     fmt_sankey_percent(share_of(flow$Area, coverage_area)),
                     ") to ", destination)
            )
          })
          detail_lines <- c(
            detail_lines,
            list(br(), strong(paste0("Losses to ", transition_end_year(stage))), br(),
                 paste0("Total: ", fmt_sankey_signed_area(-loss_total), " (",
                        fmt_sankey_percent(share_of(loss_total, coverage_area)),
                        " of coverage)"), br()),
            loss_lines
          )
        }
        
        gains <- if (nrow(incoming) > 0) {
          incoming %>% filter(as.character(from) != category)
        } else data.frame()
        if (nrow(gains) > 0) {
          gain_total <- sum(gains$Area, na.rm = TRUE)
          coverage_area <- diagram_area_for(stage, category)
          gain_lines <- lapply(seq_len(nrow(gains)), function(i) {
            flow <- gains[i, , drop = FALSE]
            origin <- as.character(flow$from)
            tags$div(
              paste0(fmt_sankey_signed_area(flow$Area), " (",
                     fmt_sankey_percent(share_of(flow$Area, coverage_area)),
                     ") from ", origin)
            )
          })
          detail_lines <- c(
            detail_lines,
            list(br(), strong(paste0("Gains from ", transition_start_year(stage - 1))), br(),
                 paste0("Total: ", fmt_sankey_signed_area(gain_total), " (",
                        fmt_sankey_percent(share_of(gain_total, coverage_area)),
                        " of coverage)"), br()),
            gain_lines
          )
        }
        
        return(do.call(div, c(
          list(style = tooltip_style(direction)),
          list(do.call(tagList, detail_lines))
        )))
      }
      
      links <- geometry$links
      if (is.null(links) || nrow(links) == 0) return(NULL)
      candidate <- links %>%
        filter(x_val > k0 + w / 2, x_val < k1 - w / 2) %>%
        mutate(t = (x_val - (k0 + w / 2)) /
                 ((k1 - w / 2) - (k0 + w / 2)),
               eased_t = (1 - cos(pi * t)) / 2,
               hover_top = a1 + (b1 - a1) * eased_t,
               hover_bottom = a0 + (b0 - a0) * eased_t) %>%
        filter(y_val >= hover_bottom, y_val <= hover_top) %>%
        arrange(flow_order)
      if (nrow(candidate) == 0) return(NULL)
      
      # Later ribbons are painted above earlier ribbons, so use the last
      # matching geometry row when ribbons touch or cross.
      flow <- candidate[nrow(candidate), , drop = FALSE]
      period <- if (is.finite(flow$k0) && flow$k0 >= 1 &&
                    flow$k0 <= length(transitions)) {
        period_description(flow$k0)
      } else {
        paste0("Stage ", flow$k0, " to ", flow$k1)
      }
      source_share <- share_of(
        flow$Area, diagram_area_for(flow$k0, as.character(flow$from))
      )
      destination_share <- share_of(
        flow$Area, diagram_area_for(flow$k1, as.character(flow$to))
      )
      global_share <- share_of(flow$Area, initial_total)
      flow_share_labels <- character(0)
      if (is.finite(source_share)) {
        flow_share_labels <- c(
          flow_share_labels,
          paste0(fmt_sankey_percent(source_share), " of source coverage")
        )
      }
      if (is.finite(destination_share)) {
        flow_share_labels <- c(
          flow_share_labels,
          paste0(fmt_sankey_percent(destination_share), " of destination coverage")
        )
      }
      if (is.finite(global_share)) {
        flow_share_labels <- c(
          flow_share_labels,
          paste0(fmt_sankey_percent(global_share), " of global")
        )
      }
      flow_measure <- paste0(
        fmt_sankey_area(flow$Area),
        if (length(flow_share_labels) > 0) {
          paste0(" (", paste(flow_share_labels, collapse = "; "), ")")
        } else ""
      )
      div(
        style = tooltip_style(if (x_val > mean(range(geometry$strata$x))) "left" else "right"),
        strong(paste0("Transition: ", period)), br(),
        strong("From: "), as.character(flow$from), br(),
        strong("To: "), as.character(flow$to), br(),
        strong(flow_measure)
      )
    })
    
    # ---- 2.2.9 Plot construction ----
    build_plot <- function(lodes_df, show_labels = FALSE, selected_trans = NULL,
                           include_legend = FALSE, geometry = NULL) {
      req(lodes_df)
      trans <- if (is.null(selected_trans)) selected_transitions() else selected_trans
      all_years    <- as.numeric(unlist(regmatches(trans, gregexpr("\\d{4}", trans))))
      unique_years <- sort(unique(all_years))
      
      # Keep the fill scale restricted to the categories present in the
      # focused diagram. The clickable HTML legend is rendered separately.
      present_cats <- intersect(category_order(),
                                unique(c(as.character(lodes_df$Category),
                                         as.character(lodes_df$Origin_Category))))
      pal_all     <- strict_palette()
      pal_present <- pal_all[present_cats]
      
      # Geometry: strata (vertical bars) and flows (origin -> destination gradient)
      if (is.null(geometry)) geometry <- sankey_geometry()
      req(geometry)
      strata_df   <- geometry$strata
      strata_plot <- strata_df %>% mutate(Category = as.character(Category))
      flows <- geometry$flows
      
      # Fill values: category colors plus one identity entry per flow slice,
      # so strata and flows share a single fill scale.
      fill_values <- pal_present
      if (!is.null(flows)) {
        keys <- unique(flows$fill_key)
        fill_values <- c(pal_present, setNames(keys, keys))
      }
      
      # Y-axis adapted to the data: "pretty" breaks spanning 0 to the largest
      # stacked total, so the scale is valid for any region size
      max_tot <- max(strata_df$y_end, na.rm = TRUE)
      if (!is.finite(max_tot) || max_tot <= 0) max_tot <- 1
      y_breaks <- pretty(c(0, max_tot), n = 7)
      y_breaks <- sort(unique(c(0, y_breaks[
        is.finite(y_breaks) & y_breaks > 0 & y_breaks <= max_tot
      ])))
      
      # Plot title
      pairs <- sapply(trans, function(x) {
        yrs <- regmatches(x, gregexpr("\\d{4}", x))[[1]]
        if (length(yrs) >= 2) paste0(yrs[1], "-", yrs[2]) else if (length(yrs) == 1) yrs[1] else x
      }, USE.NAMES = FALSE)
      title_str <- paste0("LULC Transitions of ", dataset_config()$area_label, ", ",
                          paste(pairs, collapse = " | "))
      
      w <- SANKEY_CONFIG$stratum_width
      x_data_range <- range(lodes_df$x)
      x_data_min <- x_data_range[1] - w / 2
      x_data_max <- x_data_range[2] + w / 2
      x_padding <- diff(c(x_data_min, x_data_max)) * 0.005 + 0.005
      x_limits <- c(x_data_min - x_padding, x_data_max + x_padding)
      p <- ggplot()
      
      # Layer 1: flows (drawn first, below the strata)
      if (!is.null(flows)) {
        p <- p + geom_polygon(data = flows,
                              aes(x = x, y = y, group = group, fill = fill_key),
                              color = NA, inherit.aes = FALSE, show.legend = FALSE)
      }
      
      # Layer 2: strata
      p <- p +
        geom_rect(data = strata_plot,
                  aes(xmin = x - w / 2, xmax = x + w / 2,
                      ymin = y_start, ymax = y_end, fill = Category),
                  color = NA, inherit.aes = FALSE) +
        scale_fill_manual(values = fill_values, breaks = present_cats, drop = TRUE) +
        scale_x_continuous(breaks = seq_along(unique_years), labels = unique_years,
                           expand = expansion(mult = 0, add = 0)) +
        scale_y_continuous(name = "Area (km²)", breaks = y_breaks,
                           labels = scales::label_number(big.mark = " ", decimal.mark = ","),
                           sec.axis = dup_axis(name = "Area (km²)", breaks = y_breaks),
                           expand = expansion(mult = c(0, 0), add = c(0, 0))) +
        coord_cartesian(xlim = x_limits, ylim = c(0, max_tot), expand = FALSE) +
        theme_minimal() +
        theme(legend.position = "none",
              axis.title.x = element_blank(),
              axis.text.x = element_text(size = 14, face = "bold", color = "black"),
              axis.text.y = element_text(size = 11, margin = margin(r = 2)),
              axis.text.y.right = element_text(size = 11, margin = margin(l = 2)),
              axis.title.y = element_text(size = 13, face = "bold", margin = margin(r = 6)),
              axis.title.y.right = element_text(size = 13, face = "bold", margin = margin(l = 6)),
              panel.grid.major.x = element_blank(),
              panel.grid.major.y = element_blank(),
              panel.grid.minor = element_blank(),
              plot.title = element_text(size = 16, face = "bold", hjust = 0.5, margin = margin(b = 20))) +
        ggtitle(title_str)
      
      if (show_labels) {
        lab_df <- labels_data()
        p <- p + geom_text(data = lab_df,
                           aes(x = x, y = y_mid, label = label_str, color = label_color),
                           inherit.aes = FALSE,
                           size = SANKEY_CONFIG$label_font_size,
                           angle = 90, fontface = "bold",
                           hjust = 0.5, vjust = 0.5, na.rm = TRUE) +
          scale_color_identity(guide = "none")
      }
      
      if (isTRUE(include_legend)) {
        p <- p + guides(fill = guide_legend(ncol = 3, byrow = TRUE)) +
          theme(legend.position = "bottom",
                legend.direction = "horizontal",
                legend.justification = "center",
                legend.box.just = "center",
                legend.title = element_blank(),
                legend.text = element_text(size = SANKEY_CONFIG$legend_text_size),
                legend.text.align = 0,
                legend.key.size = unit(0.3, "cm"),
                legend.key.width = unit(0.3, "cm"),
                legend.key.height = unit(0.3, "cm"),
                legend.key = element_blank(),
                legend.background = element_blank(),
                legend.box.background = element_blank(),
                legend.box = "horizontal",
                legend.margin = margin(0),
                legend.box.margin = margin(0),
                legend.spacing.x = unit(0, "pt"),
                legend.spacing.y = unit(0, "pt"))
      }
      p
    }
    
    output$sankey_plot <- renderPlot({
      lodes <- lodes_data()
      req(selected_transitions())
      validate(need(!is.null(lodes) && nrow(lodes) > 0,
                    "No incoming or outgoing flows were found for this selection."))
      build_plot(lodes, show_labels = input$show_labels,
                 selected_trans = selected_transitions(), geometry = sankey_geometry())
    }, height = function() { req(input$plot_height); input$plot_height })
    
    output$sankey_data_table <- renderTable({
      lodes <- lodes_data()
      validate(need(!is.null(lodes) && nrow(lodes) > 0,
                    "No pathway data are available for the current focus."))
      
      first_stage <- min(lodes$x)
      last_stage <- max(lodes$x)
      start_paths <- lodes %>%
        filter(x == first_stage) %>%
        transmute(alluvium_id,
                  initial_coverage = as.character(Category),
                  Area_KM2)
      end_paths <- lodes %>%
        filter(x == last_stage) %>%
        transmute(alluvium_id,
                  final_coverage = as.character(Category))
      endpoints <- inner_join(start_paths, end_paths, by = "alluvium_id")
      validate(need(nrow(endpoints) > 0,
                    "No initial-to-final pathways are available for the current focus."))
      
      total_area <- sum(endpoints$Area_KM2, na.rm = TRUE)
      validate(need(is.finite(total_area) && total_area > 0,
                    "The displayed pathways have no positive area."))
      
      years <- as.numeric(unlist(regmatches(
        selected_transitions(), gregexpr("\\d{4}", selected_transitions())
      )))
      initial_year <- if (length(years) > 0) as.character(min(years)) else NA_character_
      final_year <- if (length(years) > 0) as.character(max(years)) else NA_character_
      
      endpoints %>%
        group_by(initial_coverage, final_coverage) %>%
        summarise(Area_KM2 = sum(Area_KM2, na.rm = TRUE), .groups = "drop") %>%
        mutate(Percentage = Area_KM2 / total_area * 100,
               `Initial year` = initial_year,
               `Final year` = final_year) %>%
        arrange(desc(Area_KM2), initial_coverage, final_coverage) %>%
        transmute(`Initial year`, `Initial coverage` = initial_coverage,
                  `Final year`, `Final coverage` = final_coverage,
                  `Transition area (km²)` = vapply(Area_KM2, fmt_sankey_number, character(1)),
                  `Area share` = vapply(
                    Percentage, fmt_sankey_percent, character(1)
                  ))
    }, striped = TRUE, hover = TRUE, bordered = FALSE,
    rownames = FALSE, digits = 3)
    
    # Bound raster exports so a 10000 px display height combined with a very
    # high DPI cannot allocate an impractically large image in memory.
    export_spec <- reactive({
      height_px <- suppressWarnings(as.numeric(input$plot_height))
      if (!length(height_px) || !is.finite(height_px[1]) || height_px[1] <= 0) {
        height_px <- 500
      } else {
        height_px <- height_px[1]
      }
      
      width_key <- paste0("output_", ns("sankey_plot"), "_width")
      width_px <- suppressWarnings(as.numeric(session$clientData[[width_key]]))
      if (!length(width_px) || !is.finite(width_px[1]) || width_px[1] <= 0) {
        width_px <- round(height_px * 1.6)
      } else {
        width_px <- width_px[1]
      }
      
      requested_dpi <- suppressWarnings(as.numeric(input$export_dpi))
      if (!length(requested_dpi) || !is.finite(requested_dpi[1]) || requested_dpi[1] <= 0) {
        requested_dpi <- 300
      } else {
        requested_dpi <- requested_dpi[1]
      }
      
      width_in <- width_px / 96
      visible_lodes <- lodes_data()
      n_legend_categories <- if (is.null(visible_lodes) || nrow(visible_lodes) == 0) {
        0L
      } else {
        length(unique(as.character(visible_lodes$Category)))
      }
      legend_rows <- ceiling(n_legend_categories / 3)
      legend_height_px <- max(40, legend_rows * 28 + 16)
      canvas_height_px <- height_px + legend_height_px
      canvas_height_px <- canvas_height_px + 40
      height_in <- canvas_height_px / 96
      pixel_cap_dpi <- sqrt(40000000 / (width_in * height_in))
      dimension_cap_dpi <- 20000 / max(width_in, height_in)
      effective_dpi <- floor(min(requested_dpi, pixel_cap_dpi, dimension_cap_dpi))
      effective_dpi <- max(1, effective_dpi)
      
      list(width_in = width_in, height_in = height_in,
           requested_dpi = requested_dpi, effective_dpi = effective_dpi,
           legend_height_px = legend_height_px)
    })
    
    output$export_resolution_note <- renderUI({
      spec <- export_spec()
      if (spec$effective_dpi < spec$requested_dpi) {
        helpText(paste0("At this diagram height, PNG export is capped at ",
                        spec$effective_dpi,
                        " DPI to keep the image within safe size limits."))
      }
    })
    
    # ---- 2.2.10 Plot export ----
    output$download_plot <- downloadHandler(
      filename = function() {
        trans <- selected_transitions()
        pairs <- sapply(trans, function(x) {
          yrs <- regmatches(x, gregexpr("\\d{4}", x))[[1]]
          if (length(yrs) >= 2) paste0(yrs[1], "-", yrs[2]) else if (length(yrs) == 1) yrs[1] else x
        }, USE.NAMES = FALSE)
        paste0("transition_", safe_file_component(dataset_config()$study_area), "_",
               paste(pairs, collapse = "_"), ".png")
      },
      content = function(file) {
        req(lodes_data(), selected_transitions())
        p <- add_dataset_footer(
          build_plot(lodes_data(), show_labels = input$show_labels,
                     selected_trans = selected_transitions(), include_legend = TRUE,
                     geometry = sankey_geometry()),
          dataset_config()
        )
        spec <- export_spec()
        tmpfile <- tempfile(fileext = ".png")
        on.exit(unlink(tmpfile), add = TRUE)
        grDevices::png(filename = tmpfile, width = spec$width_in,
                       height = spec$height_in, units = "in",
                       res = spec$effective_dpi, bg = "white", type = "cairo")
        tryCatch(print(p), finally = grDevices::dev.off())
        copied <- file.copy(tmpfile, file, overwrite = TRUE)
        if (!isTRUE(copied)) stop("The PNG export could not be copied to the download file.")
      },
      contentType = "image/png"
    )
  })
}


# ==============================================================================
# MODULE 3: MAP VIEWER (PNG IMAGES WITH ZOOM AND PAN)
# ==============================================================================

# ----------------------------- 3.1 User interface -----------------------------
imageViewerUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    sidebarLayout(
      sidebarPanel(
        width = 3,
        uiOutput(ns("dataset_controls")),
        uiOutput(ns("category_selector")),
        uiOutput(ns("file_selector")),
        hr(),
        downloadButton(ns("download_map"), "Download", class = "btn-primary btn-download")
      ),
      mainPanel(
        width = 9,
        div(id = ns("map-container"), class = "map-container",
            uiOutput(ns("map_viewer"))
        )
      )
    ),
    uiOutput(ns("dev_signature"))
  )
}

# ----------------------------- 3.2 Server logic -------------------------------
imageViewerServer <- function(id, dataset_config, dataset_selection,
                              session_scope, upload_workspace,
                              session_resources) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    output$dataset_controls <- renderUI({
      dataset_controls_ui(ns, dataset_selection())
    })
    bind_dataset_controls(input, dataset_selection, session_scope,
                          upload_workspace, session_resources)
    
    output$dev_signature <- renderUI({
      dev_signature(dataset_config())
    })
    
    # ---- 3.2.1 Map types available (folders that contain at least one PNG) ----
    available_map_types <- reactive({
      config <- dataset_config()
      if (is.null(config$collection)) return(character(0))
      paths <- c(Classification = config$coverage_dir,
                 Transitions = config$transitions_dir)
      has_png <- vapply(paths, function(directory) {
        dir.exists(directory) &&
          length(list.files(directory, pattern = "\\.png$", ignore.case = TRUE)) > 0
      }, logical(1))
      paths[has_png]
    })
    
    output$category_selector <- renderUI({
      choices <- available_map_types()
      if (length(choices) == 0) {
        config <- dataset_config()
        selection <- if (is.null(config$collection)) {
          if (is.null(config$study_area)) {
            "Select a study area to see available maps."
          } else {
            paste("No collection is available for", config$study_area, "yet.")
          }
        } else {
          paste(config$study_area, config$collection, "has no PNG maps.")
        }
        return(helpText(selection))
      }
      selectInput(ns("category"), "Map type", choices = choices)
    })
    
    # ---- 3.2.2 Scan available PNG files for the selected map type ----
    available_files <- reactive({
      paths <- available_map_types()
      if (is.null(input$category) || !input$category %in% unname(paths)) {
        return(character(0))
      }
      if (!dir.exists(input$category)) return(character(0))
      list.files(input$category, pattern = "\\.png$", full.names = FALSE, ignore.case = TRUE)
    })
    
    # ---- 3.2.3 Year / period selector ----
    output$file_selector <- renderUI({
      files <- available_files()
      if (length(files) == 0) return(helpText("No map files are available for this map type."))
      clean_names <- gsub("\\.png$", "", files, ignore.case = TRUE)
      selectInput(ns("file"), "Year or period", choices = setNames(files, clean_names))
    })
    
    # ---- 3.2.4 Image rendering ----
    output$map_viewer <- renderUI({
      paths <- available_map_types()
      if (length(paths) == 0) {
        return(helpText("No maps are available for the selected area and collection."))
      }
      files <- available_files()
      if (length(files) == 0) return(helpText("No map files are available for this map type."))
      if (is.null(input$file) || !input$file %in% files) {
        return(helpText("Select a year or period to display its map."))
      }
      config <- dataset_config()
      map_type <- names(paths)[match(input$category, unname(paths))]
      map_folder <- if (identical(map_type, "Classification")) "coverage" else "transitions"
      prefix <- map_resource_prefix(
        config$study_area, config$collection, map_folder,
        config$resource_scope
      )
      img_src <- paste0(prefix, "/", utils::URLencode(input$file))
      tags$img(
        id = ns("lulc_img"),
        src = img_src,
        style = "width: 100%; transform-origin: 0 0; transition: transform 0.1s ease-out;"
      )
    })
    
    # ---- 3.2.5 Download of the original file ----
    output$download_map <- downloadHandler(
      filename = function() {
        req(input$file)
        input$file
      },
      content = function(file) {
        req(input$file, input$category, input$file %in% available_files())
        export_map_with_footer(
          file.path(input$category, input$file), file, dataset_config()
        )
      }
    )
    
    # ---- 3.2.6 Zoom (mouse wheel) and pan (click and drag) via JavaScript ----
    observe({
      script <- sprintf(
        "
        $(document).on('shiny:visualchange', function(event) {
          var el = document.getElementById('%s');
          if(!el) return;
          
          var scale = 1, panning = false, x = 0, y = 0, start = { x: 0, y: 0 };
          
          function setTransform() {
            el.style.transform = 'translate(' + x + 'px, ' + y + 'px) scale(' + scale + ')';
          }
          
          el.onwheel = function(e) {
            e.preventDefault();
            var delta = e.deltaY || e.detail || e.wheelDelta;
            if (delta < 0) scale *= 1.1; else scale /= 1.1;
            scale = Math.min(Math.max(0.5, scale), 20);
            setTransform();
          };
          
          el.onmousedown = function(e) {
            e.preventDefault();
            panning = true;
            start = { x: e.clientX - x, y: e.clientY - y };
          };
          
          window.onmouseup = function(e) { panning = false; };
          
          window.onmousemove = function(e) {
            if (!panning) return;
            x = e.clientX - start.x;
            y = e.clientY - start.y;
            setTransform();
          };
        });
        ",
        ns("lulc_img")
      )
      shiny::insertUI(
        selector = "head",
        where = "beforeEnd",
        ui = tags$script(HTML(script)),
        immediate = TRUE
      )
    })
  })
}


# ==============================================================================
# MAIN APPLICATION (TAB NAVIGATION)
# ==============================================================================

# Common CSS to unify the style of the sidebars and the map container
common_css <- "
.sidebarPanel {
  background-color: white;
  border-radius: 8px;
  padding: 15px;
  box-shadow: 0 2px 5px rgba(0,0,0,0.1);
}
.map-container {
  width: 100%;
  height: 90vh;
  overflow: hidden;
  cursor: grab;
  background: #eee;
  border-radius: 10px;
  position: relative;
}
.map-container:active { cursor: grabbing; }
img { 
  user-select: none; 
  -webkit-user-drag: none;
}
.btn-download {
  width: 100%;
  font-weight: bold;
}
.sankey-legend,
.coverage-plot-legend {
  display: flex;
  justify-content: center;
  margin: 12px auto 4px;
  padding: 0;
  width: 100%;
}
.sankey-legend-grid,
.coverage-plot-legend-grid {
  display: grid;
  grid-template-columns: repeat(3, minmax(0, max-content));
  gap: 2px 16px;
  width: max-content;
  max-width: 100%;
  margin: 0 auto;
  padding: 0;
}
.sankey-legend-grid.is-single,
.coverage-plot-legend-grid.is-single {
  grid-template-columns: minmax(0, max-content);
  width: max-content;
  max-width: 100%;
}
.sankey-legend-grid.is-double,
.coverage-plot-legend-grid.is-double {
  grid-template-columns: repeat(2, minmax(0, max-content));
  width: max-content;
  max-width: 100%;
}
.sankey-legend-item,
.coverage-plot-legend-item {
  display: flex;
  align-items: center;
  gap: 4px;
  width: 100%;
  min-width: 0;
  padding: 4px 0;
  border: 0;
  border-radius: 0;
  background: transparent;
  color: #333;
  font: inherit;
  font-size: 12px;
  line-height: 1.25;
  text-align: left;
}
.sankey-legend-item {
  cursor: pointer;
}
.sankey-legend-item:hover {
  color: #111;
  text-decoration: underline;
}
.sankey-legend-item:focus-visible {
  outline: 2px solid #337ab7;
  outline-offset: 1px;
}
.sankey-legend-item.is-selected {
  font-weight: 600;
  text-decoration: underline;
}
.sankey-legend-swatch,
.coverage-plot-legend-swatch {
  display: inline-block;
  flex: 0 0 14px;
  width: 14px;
  height: 14px;
  margin: 0;
  border: 0;
  border-radius: 0;
}
.sankey-legend-label,
.coverage-plot-legend-label {
  min-width: 0;
  overflow-wrap: anywhere;
}
@media (max-width: 767px) {
  .sankey-legend-grid:not(.is-single):not(.is-double),
  .coverage-plot-legend-grid:not(.is-single):not(.is-double) {
    grid-template-columns: repeat(2, minmax(0, max-content));
  }
}
@media (max-width: 479px) {
  .sankey-legend-grid:not(.is-single):not(.is-double),
  .coverage-plot-legend-grid:not(.is-single):not(.is-double) {
    grid-template-columns: minmax(0, max-content);
  }
}
.sankey-table-scroll {
  margin-top: 16px;
  max-height: 630px;
  overflow: auto;
  border: 1px solid #d9dee5;
  border-radius: 5px;
  background: #fff;
}
.sankey-table-scroll table {
  margin-bottom: 0;
}
.sankey-table-scroll thead th {
  position: sticky;
  top: 0;
  z-index: 1;
  background: #f7f8fa;
}
"

ui <- navbarPage(
  title = "LULC",
  header = tags$head(tags$style(HTML(common_css))),
  tabPanel("Transitions",          lulcTransitionsUI("trans")),
  tabPanel("Coverage",             lulcVisualizerUI("viz")),
  tabPanel("Map Viewer",           imageViewerUI("img"))
)

register_collection_map_resources <- function(root = APP_DATA_ROOT,
                                              resource_scope = "default") {
  registered_prefixes <- character(0)
  for (study_area in discover_study_areas(root)) {
    for (collection in discover_collections(study_area, root)) {
      config <- make_dataset_config(
        study_area, collection, root, resource_scope
      )
      folders <- c(coverage = config$coverage_dir,
                   transitions = config$transitions_dir)
      for (folder in names(folders)) {
        directory <- unname(folders[folder])
        if (is.null(directory) || !dir.exists(directory)) next
        prefix <- map_resource_prefix(
          study_area, collection, folder, resource_scope
        )
        registered <- tryCatch({
          shiny::addResourcePath(
            prefix = prefix,
            directoryPath = normalizePath(
              directory, winslash = "/", mustWork = TRUE
            )
          )
          TRUE
        }, error = function(e) FALSE)
        if (isTRUE(registered)) registered_prefixes <- c(registered_prefixes, prefix)
      }
    }
  }
  unique(registered_prefixes)
}

register_collection_map_resources()

server <- function(input, output, session) {
  upload_workspace <- tempfile(pattern = "lulc-session-")
  if (!dir.create(upload_workspace, recursive = TRUE, showWarnings = FALSE)) {
    stop("A temporary workspace could not be created for this session.")
  }
  session_scope <- paste0(
    "session_", gsub("[^A-Za-z0-9]", "", basename(tempfile()))
  )
  session_resources <- new.env(parent = emptyenv())
  session_resources$prefixes <- character(0)
  session_resources$uploads <- character(0)
  session$onSessionEnded(function() {
    for (prefix in unique(session_resources$prefixes)) {
      try(shiny::removeResourcePath(prefix), silent = TRUE)
    }
    unlink(upload_workspace, recursive = TRUE, force = TRUE)
  })
  
  initial_area <- default_study_area(root = APP_DATA_ROOT)
  initial_collection <- if (is.null(initial_area)) NULL else {
    default_collection(initial_area, root = APP_DATA_ROOT)
  }
  initial_selection <- list(
    data_mode = "default",
    data_root = APP_DATA_ROOT,
    resource_scope = "default",
    study_area = initial_area,
    collection = initial_collection
  )
  session_resources$selections <- list(
    default = initial_selection,
    custom = NULL
  )
  dataset_selection <- reactiveVal(initial_selection)
  
  active_dataset <- reactive({
    selection <- dataset_selection()
    make_dataset_config(
      selection$study_area, selection$collection,
      root = selection$data_root,
      resource_scope = selection$resource_scope
    )
  })
  
  # Initialize module servers
  lulcVisualizerServer(
    "viz", active_dataset, dataset_selection,
    session_scope, upload_workspace, session_resources
  )
  lulcTransitionsServer(
    "trans", active_dataset, dataset_selection,
    session_scope, upload_workspace, session_resources
  )
  imageViewerServer(
    "img", active_dataset, dataset_selection,
    session_scope, upload_workspace, session_resources
  )
}

# Run the application
shinyApp(ui = ui, server = server)
