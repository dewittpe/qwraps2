library(qwraps2)

# use the example and check the results
e <- new.env()
example("lazyload_cache_dir", local = e)

stopifnot(isTRUE(all.equal(e$kenv$mpg_by_wt_hp, e$env1$mpg_by_wt_hp)))
stopifnot(isTRUE(all.equal(e$env1$mpg_by_wt_hp, e$env3$mpg_by_wt_hp)))

stopifnot(isTRUE(all.equal(e$kenv$mpg_by_wt_hp_am, e$env2$mpg_by_wt_hp_am)))
stopifnot(isTRUE(all.equal(e$env2$mpg_by_wt_hp_am, e$env3$mpg_by_wt_hp_am)))

stopifnot(isTRUE(all.equal(e$kenv$x, exp(1))))
stopifnot(isTRUE(all.equal(e$env1$x, pi)))
stopifnot(isTRUE(all.equal(e$env2$x, exp(1))))
stopifnot(isTRUE(all.equal(e$env3$x, exp(1))))

################################################################################
##                              Extended testing                              ##

local({
  tmpdir <- tempfile("lazyload_formats_")
  dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE))

  # Create the numbered .rds layout independently of knitr's installed version.
  cache <- file.path(tmpdir, "cache")
  dir.create(cache)
  modern_base <- file.path(cache, paste0("modern_", strrep("b", 32), "."))
  modern_values <- list2env(list(modern_x = 1, modern_y = 2))
  xfun::lazy_save(c("modern_x", "modern_y"), path = modern_base,
                  envir = modern_values)
  stopifnot(any(grepl("modern_.*\\.0\\.rds$", list.files(cache))))

  modern <- new.env()
  lazyload_cache_labels("modern", path = cache, envir = modern, verbose = FALSE)
  stopifnot(identical(modern$modern_x, 1),
            identical(modern$modern_y, 2))

  filtered <- new.env()
  lazyload_cache_labels("modern", path = cache, envir = filtered,
                        verbose = FALSE, filter = function(x) x == "modern_y")
  stopifnot(identical(ls(filtered), "modern_y"),
            identical(filtered$modern_y, 2))

  # Older caches still use an .rdx index and .rdb database.
  oldbase <- file.path(cache, paste0("legacy_", strrep("a", 32)))
  tools:::makeLazyLoadDB(list(legacy_x = 3, legacy_y = 4), oldbase)

  legacy <- new.env()
  lazyload_cache_labels("legacy", path = cache, envir = legacy, verbose = FALSE)
  stopifnot(identical(legacy$legacy_x, 3),
            identical(legacy$legacy_y, 4))

  legacy_filtered <- new.env()
  lazyload_cache_labels("legacy", path = cache, envir = legacy_filtered,
                        verbose = FALSE, filter = function(x) x == "legacy_y")
  stopifnot(identical(ls(legacy_filtered), "legacy_y"),
            identical(legacy_filtered$legacy_y, 4))

  all_cache <- new.env()
  lazyload_cache_dir(path = cache, envir = all_cache, verbose = FALSE)
  stopifnot(identical(all_cache$modern_x, 1),
            identical(all_cache$legacy_x, 3))
})

################################################################################
#                                 End of File                                  #
################################################################################
