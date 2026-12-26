# CI execution time

The single check job runs once per Emacs version (29.4, 30.1 and 31.1).
The checkout and setup actions use release tags matching actions.lock.
PR concurrency cancels superseded runs and the timeout is 15 minutes.
There is no explicit Nix or Cargo build, dependency fetch in Make,
source tool build, jobs cap or duplicate check within a matrix leg.
Setup action and queue times are outside the measurement.

## One measured option

GNU Make can overlap lint and independent byte compilation while
respecting the navbar, item and test dependency chain. Each pair below
runs `make check` then `make -j3 check` in the Cloud VM with Emacs 30.1.
Each invocation starts after an untimed `make clean`. All ten pass.

| Pair | Serial seconds | Parallel seconds | Saved seconds |
| --- | ---: | ---: | ---: |
| 1 | 3.630668 | 2.857093 | 0.773575 |
| 2 | 2.884456 | 1.904644 | 0.979812 |
| 3 | 2.553793 | 2.649751 | -0.095958 |
| 4 | 2.149638 | 1.675145 | 0.474493 |
| 5 | 1.818079 | 1.695209 | 0.122870 |

Median paired saving is 0.474493 seconds per local check. One regression
and unmeasured hosted runner variance limit confidence. Keep the workflow
unchanged pending confirmation on the matrix. Applied savings are 0 seconds.
