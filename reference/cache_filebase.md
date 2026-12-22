# Display Name for a Chunk Cache

Remove the chunk hash and cache index extension from a cache file path
for messages and interactive prompts. The resulting path is for display
only; the two cache formats require different paths when loading.

## Usage

``` r
cache_filebase(file)
```

## Arguments

- file:

  path to a `.rdx` or `.0.rds` cache index file.

## Value

A character string containing the path through the chunk label.
