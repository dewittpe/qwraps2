#' Lazyload Cache
#'
#' Lazyload Cached label(s) or a whole directory.
#'
#' These functions are helpful for loading cached chunks into an interactive R
#' session.  Consider the following scenario: you use knitr and have cached
#' chunks for lazyloading.  You've created the document, close up your IDE and
#' move on to the next project.  Later, you revisit the initial project and need
#' to retrieve the objects created in the cached chunks.  One option is to
#' reevaluate all the code, but this could be time consuming.  The other option
#' is to use \code{lazyload_cache_labels} or \code{lazyload_cache_dir} to
#' quickly (lazy)load the chunks into an active R session.
#'
#' Use \code{lazyload_cache_dir} to load a whole directory of cached objects.
#'
#' Use \code{lazyload_cache_labels} to load an explicit set of cached chunks.
#' Both the older \code{.rdx}/\code{.rdb} and newer numbered \code{.rds}
#' cache formats are supported.
#'
#' @param path the path to the cache directory.
#' @param envir the environment to load the objects into
#' @param ask if TRUE ask the user to confirm loading each database found in
#' \code{path}
#' @param verbose if TRUE display the chunk labels being loaded
#' @param ... additional arguments passed to \code{\link[base]{list.files}}.
#'
#' @examples
#' # this example is based on \url{https://stackoverflow.com/a/41439691/1104685}
#'
#' # create a temp directory for a and place a .Rmd file within
#' tmpdir <- normalizePath(paste0(tempdir(), "/llcache_eg"), mustWork = FALSE)
#' tmprmd <- tempfile(pattern = "report", tmpdir = tmpdir, fileext = "Rmd")
#' dir.create(tmpdir)
#' oldwd <- getwd()
#' setwd(tmpdir)
#'
#' # build an example .Rmd file
#' # note that the variable x is created in the first chunk and then overwritten
#' # in the second chunk
#' cat("---",
#'     "title: \"A Report\"",
#'     "output: html_document",
#'     "---",
#'     "",
#'     "```{r first-chunk, cache = TRUE}",
#'     "mpg_by_wt_hp <- lm(mpg ~ wt + hp, data = mtcars)",
#'     "x_is_pi <- pi",
#'     "x <- pi",
#'     "```",
#'     "",
#'     "```{r second-chunk, cache = TRUE}",
#'     "mpg_by_wt_hp_am <- lm(mpg ~ wt + hp + am, data = mtcars)",
#'     "x_is_e <- exp(1)",
#'     "x <- exp(1)",
#'     "```",
#'     sep = "\n",
#'     file = tmprmd)
#'
#' # knit the file.  evaluate the chunks in a new environment so we can compare
#' # the objects after loading the cache.
#' kenv <- new.env()
#' knitr::knit(input = tmprmd, envir = kenv)
#'
#' # The objects defined in the .Rmd file are now in kenv
#' ls(envir = kenv)
#'
#' # view the cache
#' list.files(path = tmpdir, recursive = TRUE)
#'
#' # create three more environment, and load only the first chunk into the
#' # first, and the second chunk into the second, and then load all of the
#' # cache into the third
#' env1 <- new.env()
#' env2 <- new.env()
#' env3 <- new.env()
#'
#' lazyload_cache_labels(labels = "first-chunk",
#'                       path = paste0(tmpdir, "/cache"),
#'                       envir = env1)
#'
#' lazyload_cache_labels(labels = "second-chunk",
#'                       path = paste0(tmpdir, "/cache"),
#'                       envir = env2)
#'
#' lazyload_cache_dir(path = paste0(tmpdir, "/cache"), envir = env3)
#'
#' # Look at the contents of each of these environments
#' ls(envir = kenv)
#' ls(envir = env1)
#' ls(envir = env2)
#' ls(envir = env3)
#'
#' # The regression models are only fitted once and should be the same in all the
#' # environments where they exist, as should the variables x_is_e and x_is_pi
#' all.equal(kenv$mpg_by_wt_hp, env1$mpg_by_wt_hp)
#' all.equal(env1$mpg_by_wt_hp, env3$mpg_by_wt_hp)
#'
#' all.equal(kenv$mpg_by_wt_hp_am, env2$mpg_by_wt_hp_am)
#' all.equal(env2$mpg_by_wt_hp_am, env3$mpg_by_wt_hp_am)
#'
#' # The value of x, however, should be different in the different
#' # environments.  For kenv, env2, and env3 the value should be exp(1) as that
#' # was the last assignment value.  In env1 the value should be pi as that is
#' # the only relevant assignment.
#'
#' all.equal(kenv$x, exp(1))
#' all.equal(env1$x, pi)
#' all.equal(env2$x, exp(1))
#' all.equal(env3$x, exp(1))
#'
#' # cleanup
#' setwd(oldwd)
#' unlink(tmpdir, recursive = TRUE)
#'
#' @export
#' @rdname lazyload_cache
lazyload_cache_dir <- function(path = "./cache", envir = parent.frame(), ask = FALSE, verbose = TRUE, ...) {
  files <- do.call(list.files, list(path = path, pattern = "(\\.rdx|\\.0\\.rds)$", full.names = TRUE, ...))

  load_these <- rep(TRUE, length(files))

  if (ask) {
    for (i in seq_along(files)) {
      answer <- readline(prompt = paste("load database:", cache_filebase(files[i]), "(y/n)"))
      load_these[i] <- answer %in% c("Yes", "yes", "Y", "y")
    }
  }

  files <- files[load_these]

  if (!verbose) {
    lapply(files, load_cache_file, envir = envir)
  } else {
    lapply(files,
           function(x, envir) {
             message(paste("Lazyloading:", cache_filebase(x)))
             load_cache_file(x, envir = envir) },
           envir = envir)
  }

  invisible()
}

#' @param labels a character vector of the chunk labels to load.
#' @param filter an optional function which, when called on a character vector
#' of object names, returns a logical vector selecting the objects to load.
#' @export
#' @rdname lazyload_cache
lazyload_cache_labels <- function(labels, path = "./cache/", envir = parent.frame(), verbose = TRUE, filter, ...) {
  available <- do.call(list.files, list(path = path, pattern = "_[0-9a-f]{32}(\\.rdx|\\.0\\.rds)$", full.names = TRUE, ...))
  available_labels <- sub("_[0-9a-f]{32}(\\.rdx|\\.0\\.rds)$", "", basename(available))
  files <- available[available_labels %in% labels]

  lfound <- labels %in% available_labels

  if (!all(lfound)) {
    message(paste0("label(s)\n", paste(paste0("  ", labels[!lfound]), collapse = "\n"), "\nnot found in path '", path, "\n\n",
                   "Available labels:\n", paste(paste0("  ", unique(available_labels)), collapse = "\n")))
    warning("Nothing loaded", call. = FALSE)
  } else {

    if (!verbose) {
      lapply(files, load_cache_file, envir = envir, filter = filter)
    } else {
      lapply(files,
             function(x, envir, filter) {
               message(paste("Lazyloading", cache_filebase(x)))
               load_cache_file(x, envir = envir, filter = filter) },
             envir = envir,
             filter = filter)
    }
  }
  invisible()
}

#' Display Name for a Chunk Cache
#'
#' Remove the chunk hash and cache index extension from a cache file path for
#' messages and interactive prompts. The resulting path is for display only;
#' the two cache formats require different paths when loading.
#'
#' @param file path to a \code{.rdx} or \code{.0.rds} cache index file.
#' @return A character string containing the path through the chunk label.
#' @keywords internal
cache_filebase <- function(file) {
  sub("_[0-9a-f]{32}(\\.rdx|\\.0\\.rds)$", "", file)
}

#' Load One Chunk Cache
#'
#' Dispatch to base R's \code{lazyLoad()} for a legacy \code{.rdx}/\code{.rdb}
#' cache or \code{xfun::lazy_load()} for a numbered \code{.rds} cache. An
#' optional filter selects object names without forcing the selected objects
#' when using the newer format.
#'
#' @param file path to a \code{.rdx} or \code{.0.rds} cache index file.
#' @param envir environment to receive cached objects.
#' @param filter optional function returning a logical vector for a vector of
#' object names. A missing argument loads all objects.
#' @return The return value is unspecified; this function is called to
#' populate \code{envir}.
#' @keywords internal
load_cache_file <- function(file, envir, filter) {
  if (grepl("\\.0\\.rds$", file)) {
    # xfun appends "0.rds" to this prefix to find the index.
    filebase <- sub("0\\.rds$", "", file)
    if (missing(filter)) {
      xfun::lazy_load(filebase, envir = envir)
    } else {
      # Load promises into a temporary environment, then copy only bindings
      # selected by filter. Do not force the cached objects during filtering.
      cache <- new.env(parent = emptyenv())
      names <- xfun::lazy_load(filebase, envir = cache)
      for (name in names[filter(names)]) {
        local({
          # Give each delayed binding its own name before the loop advances.
          object <- name
          delayedAssign(object, get(object, envir = cache, inherits = FALSE),
                        assign.env = envir)
        })
      }
    }
  } else {
    # base::lazyLoad() expects the shared prefix of the .rdx and .rdb files.
    filebase <- sub("\\.rdx$", "", file)
    if (missing(filter)) {
      lazyLoad(filebase, envir = envir)
    } else {
      lazyLoad(filebase, envir = envir, filter = filter)
    }
  }
}
