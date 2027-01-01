# hive-shape-bash

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-bash.svg)](https://clojars.org/io.github.hive-agi/hive-shape-bash)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-bash)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-bash/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-bash/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-bash/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Shell as data. A pure-Clojure parser for POSIX sh and bash, and an effects
analysis over the tree it produces.

```clojure
(require '[hive-shape-bash.parse :as p]
         '[hive-shape-bash.effects :as fx])

(p/parse "make > log 2>&1 &")
;; => {:ok {:type :script :items [...]} :diagnostics []}

(fx/analyze "timeout 1700 bash \"$HOME/x/scan.sh\""
            {:read-script slurp-or-nil :vars {"HOME" home}})
;; => {:invocations [{:head "bash" ...} {:head "find" :via :script ...} ...]
;;     :unresolved  []
;;     :diagnostics []}
```

## Install

```clojure
io.github.hive-agi/hive-shape-bash {:mvn/version "0.2.1"}
```

## What it reads

Words with every quoting form, parameter and command substitution, backticks,
arithmetic, process substitution, redirections and here-documents, pipelines,
`&&` / `||` lists, background `&`, subshells and groups, `if`, `while`,
`until`, `for`, `select`, `case`, function definitions, `[[ ]]` and `(( ))`.

Parsing is total. Text bash would reject comes back as a partial tree plus
diagnostics; nothing throws.

## What the effects analysis answers

`analyze` lists every command the text would run. It reads through wrappers
(`env`, `nice`, `nohup`, `timeout`, `xargs` and others), into `$(...)`,
`sh -c` payloads, `eval`, `find -exec`, and into script files run with
`bash f`, `source f` or `. f`. Script files are reached through the
`IScriptSource` port (or a plain `:read-script` fn), so the library touches no
filesystem. A script that cannot be read is listed under `:unresolved`.

Views over the invocations: `writes`, `reads`, `heads`,
`unbounded-background`, `segments`.

## Checking it against bash

```
clojure -M:test
clojure -X:corpus :root '".."'
```

The corpus task parses every shell script under a directory here and with
`bash -n`, and lists the scripts bash accepts that this parser has a
diagnostic for.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
