# From the package root: source("scripts/load_data.R")
# Tables are keyed by package-relative path, including subdirectories.
load_poorfund <- function(root = ".") {
  read_table <- function(path, spec) {
    x <- readr::read_csv(path, col_types = spec, na = "", name_repair = "check_unique",
                         num_threads = 1, lazy = FALSE, progress = FALSE)
    readr::stop_for_problems(x)
    x
  }
  schema <- read_table(file.path(root, "docs", "variable_definitions.csv"),
                       readr::cols(.default = readr::col_character()))
  files <- list.files(root, pattern = "\\.csv(\\.gz)?$", recursive = TRUE)
  files <- files[!startsWith(files, "replication/output/")]
  parsers <- list(character = readr::col_character(), double = readr::col_double(),
                  logical = readr::col_logical())
  tables <- setNames(vector("list", length(files)), files)
  for (file in files) {
    fields <- schema[schema$file == file, ]
    spec <- if (nrow(fields)) {
      do.call(readr::cols, setNames(unname(parsers[fields$type]), fields$variable))
    } else readr::cols(.default = readr::col_character())
    tables[[file]] <- read_table(file.path(root, file), spec)
    if (nrow(fields) && !setequal(names(tables[[file]]), fields$variable))
      stop("Header differs from the codebook in ", file)
  }
  inventory <- tables[["docs/data_inventory.csv"]]
  for (i in seq_len(nrow(inventory))) {
    file <- inventory$file[i]
    if (!file %in% names(tables) || nrow(tables[[file]]) != as.integer(inventory$rows[i]))
      stop("Missing file or unexpected row count in ", file)
  }
  tables
}
poorfund <- load_poorfund()
message(length(poorfund), " CSV files loaded.")

