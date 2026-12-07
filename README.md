
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sdclink

`sdclink` is a small server-client structure intended to be used as an
accessible and low-maintenance (spatial) linking tool for secure remote
access infrastructures of research data centers. It emerged out of the
problem that (regional) identifiers in survey datasets can easily be
copied or exfiltrated from virtual desktops and linked back to public or
scientific use files.

As a solution, `sdclink` replaces all direct identifiers in the
scientific use file with a single pseudonymous identifier. It performs
all linking activities securely outside of the user’s view and returns
only the shuffled and pruned linking result. `sdclink` is meant for
situations where users need to work with (regional) identifiers but
should not be able to view them directly.

<img height="500" src="sdclink.png">

## Install

`sdclink` consists of two R packages: one for the client side and one
for the server side.

On a virtual desktop, install the client package:

``` r
pak::pkg_install("github::jslth/sdclink/client")
```

Ideally, install the server package in a local library path and not in
the default library path:

``` r
pak::pkg_install("github::jslth/sdclink/server", lib = "./<local_R_lib>")
```

## Setting up `sdclink`

In `example/`, I have included an example on how to use `sdclink` using
dummy data. To use `sdclink`, the host service must be running in the
background at all times. Users can send requests to the server and to be
able to respond, the tool must be running. To make this as easy as
possible, `sdclink` can exploit the Windows task scheduler using
`register_task()`.

To run the `sdclink` server, `example/setup.R` runs the function
`serve()` in a loop. You only have to provide a vector of files to
register on the server and, optionally, a couple of security settings.

``` r
# setup.R

library(sdclink.server)

# Define any extra methods to register on the server.
# register_method(function(x, y) x + y, name = "add")

serve(
  files = c(lookup = "lookup.csv"),
  pipe = "sdclink",
  sddl = default_security(), # use `allow_user()` to allow only a specific user
  log_path = "sdclink.log",  # log output is written here
  rate_limit = 30,           # to limit the request frequency
  max_len = 10485760         # to limit the request size
)
```

This file can be registered as a task, so that it can be started or
stopped by the user or the system on demand.

``` r
register_task("setup.R", dir = "example")
```

## Letting users link

Once registered as a task, users can use the client package to perform
linking tasks. By default, users have to manually start the linking
service, however, you can decide to have automatically it start on
system startup.

``` r
library(sdclink)

sdclink_start()
```

For exemplary use, I link a dummy survey dataset and a context dataset
with each other:

``` r
survey <- read.csv("example/anon_data.csv")
print(head(survey))
#>        pid di02a age sex mstat id01
#> 1 Ak7RMqTR     7  48   2     5    1
#> 2 AabHgXWU    16  41   1     2    3
#> 3 AITufA4F    20  47   2     1    4
#> 4 A4jqxFEt    12  45   2     4    1
#> 5 AONRIj0Z    10  42   1     1    1
#> 6 AzuuFnEt    10  43   3     2    1
```

``` r
context <- read.csv("example/context.csv")
print(head(context))
#>        ags   income
#> 1 10041100 2125.344
#> 2 10041511 2069.785
#> 3 10041512 2096.926
#> 4 10041513 2180.177
#> 5 10041514 2360.299
#> 6 10041515 2184.014
```

``` r
linked <- sdc_link(survey, context, by = c("pid" = "ags"), type = "ags")
print(head(linked))
#>        pid di02a age sex mstat id01 income
#> 1 AIaMzucs    18  45   2     2    4   2130
#> 2 ANUkbARR    18  40   2     4    3   2300
#> 3 AGVt0IZP     9  51   2     2    1   2200
#> 4 AIaMzucs     8  47   2     2    1   2130
#> 5 AOxa8FBL    16  42   2     3    3   2280
#> 6 AGVt0IZP    11  47   1     2    1   2200
```

``` r
sdclink_stop()
```

## Logging

After each interaction with the server, `sdclink` writes logs. These
logs are designed to reconstruct what a user is linking and whether it
succeeded.

``` log
INFO [2026-12-07 17:18:41] Waiting for client...
INFO [2026-12-07 17:29:00] Client connected.
INFO [2026-12-07 17:29:00]   SID:       S-1-5-21-****-****-****-1001
INFO [2026-12-07 17:29:00]   Rights:    not elevated
INFO [2026-12-07 17:29:00]   Integrity: medium
INFO [2026-12-07 17:29:00] Payload received.
INFO [2026-12-07 17:29:00] Performing function call to link...
INFO [2026-12-07 17:29:00] Received context data with 52 rows and 2 columns.
INFO [2026-12-07 17:29:00] Linking by ags.
INFO [2026-12-07 17:29:00] Request processed.
SUCCESS [2026-12-07 17:29:00] Sending result back.
INFO [2026-12-07 17:18:41] Waiting for client...
```
