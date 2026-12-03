# Robust `BioSIM::generateWeather()` wrapper: request staggering + exponential-backoff retry

The BioSIM web API can be slow or transiently unavailable when many
requests arrive at once, and the `BioSIM` R client exposes no
timeout/retry/delay knobs (`biosimclient.config()` only tunes
`nbNearestNeighbours` and climate-generation/test flags). A bare
`generateWeather()` call therefore has no protection: a transient
failure aborts the whole fetch, and a stalled call hangs indefinitely.
This wrapper adds (all tunable via
[`options()`](https://rdrr.io/r/base/options.html)):

- a random pre-request **stagger delay** so concurrent `furrr` workers
  don't hit the server in lockstep – `landisutils.biosim.request_delay`
  = `c(min, max)` seconds (default `c(1, 5)`);

- **exponential backoff with jitter** on failure –
  `landisutils.biosim.max_attempts` (default `5L`) total tries, waiting
  `landisutils.biosim.backoff_base * 2^(attempt - 1)` seconds (base
  default `15`) between tries, so repeated failures back off
  progressively (gentler on an overwhelmed server);

- an optional **per-attempt time limit** – `landisutils.biosim.timeout`
  seconds (default `Inf` = off). With a finite limit each attempt runs
  in a child R process
  ([`callr::r()`](https://callr.r-lib.org/reference/r.html)), which
  starts its own J4R client and JVM; at the limit the child and every
  process it started are killed and the attempt counts as failed. An
  in-process limit could not end a request the server never answers,
  because J4R waits for the reply in
  [`utils::read.socket()`](https://rdrr.io/r/utils/read.socket.html),
  which R cannot interrupt. The child costs a JVM start per attempt, so
  with no limit the call runs in this process.

## Usage

``` r
.biosim_generate_weather(...)
```

## Arguments

- ...:

  passed verbatim to
  [`BioSIM::generateWeather()`](https://rdrr.io/pkg/BioSIM/man/generateWeather.html).

## Value

the
[`BioSIM::generateWeather()`](https://rdrr.io/pkg/BioSIM/man/generateWeather.html)
result; errors after exhausting `max_attempts`.

## Details

NOTE: these options are read at call time INSIDE the fetch (which often
runs in a `furrr`/`crew` worker), so to tune them set the
[`options()`](https://rdrr.io/r/base/options.html) somewhere the worker
inherits – e.g. the project `.Rprofile` – NOT a file only the main
process sources (a `targets` `_local.R`).
