# fluff roadmap

fluff ends when two libraries replace it, both used through [fo](https://github.com/lazy-fortran/fo). It only gets repairs until then.

| Part of fluff | Replaced by |
|---|---|
| rules on correctness and speed (C001 to C004, P001 to P007), unused variables, missing `intent` | [fortcheck](https://github.com/lazy-fortran/fortcheck) |
| formatter and rules on layout | [fortfmt](https://github.com/lazy-fortran/fortfmt) |
| editor server, configuration, cache | fo |

This repository is archived when `fo lint --deep` and `fo fmt --deep` no longer start it. The
[design of the toolchain](https://github.com/lazy-fortran/.github/blob/main/TOOLCHAIN.md) gives the reasons.
