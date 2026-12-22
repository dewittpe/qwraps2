# Load One Chunk Cache

Dispatch to base R's
[`lazyLoad()`](https://rdrr.io/r/base/lazyload.html) for a legacy
`.rdx`/`.rdb` cache or
[`xfun::lazy_load()`](https://rdrr.io/pkg/xfun/man/lazy_save.html) for a
numbered `.rds` cache. An optional filter selects object names without
forcing the selected objects when using the newer format.

## Usage

``` r
load_cache_file(file, envir, filter)
```

## Arguments

- file:

  path to a `.rdx` or `.0.rds` cache index file.

- envir:

  environment to receive cached objects.

- filter:

  optional function returning a logical vector for a vector of object
  names. A missing argument loads all objects.

## Value

The return value is unspecified; this function is called to populate
`envir`.
