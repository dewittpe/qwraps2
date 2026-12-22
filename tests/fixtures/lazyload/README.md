# Legacy knitr cache fixture

`historical_e8c93f3d331856ba171b57e5f34d3a3e.rdx` and its matching
`.rdb` contain `historical_x = 5` and `historical_y = 6`. They were produced
on 2026-12-21 by knitr 1.50, installed from its CRAN source archive, with
R 4.6.2 and xfun 0.64. The R session used
`R_DEFAULT_SERIALIZE_VERSION=2`. The source document contained one chunk:

````markdown
```{r historical, cache=TRUE, cache.path="cache/"}
historical_x <- 5
historical_y <- 6
```
````

Keep both files together when updating the fixture. Only the `.rdx`/`.rdb`
pair is needed by the qwraps2 cache loader; knitr also
wrote `.RData` and `__packages` files. The index uses R serialization version
2. The knitr archive was
<https://cran.r-project.org/src/contrib/Archive/knitr/knitr_1.50.tar.gz>
(SHA-256 `105f5e8420ad766c94b96a787cb3ce368d12ef8702f867d0515c4fce728e2f41`).
