# clj-async-profiler

Low-overhead sampling profiler for Clojure on the JVM, built on async-profiler. It produces interactive HTML flamegraphs.

## Quick Start

```clojure
;; deps.edn alias
{:aliases {:profile {:extra-deps {com.clojure-goes-fast/clj-async-profiler {:mvn/version "1.9.0"}}
                     :jvm-opts ["-Djdk.attach.allowAttachSelf"]}}}
```

```clojure
(require '[clj-async-profiler.core :as prof])

(prof/profile (dotimes [_ 1000] (reduce + (range 100000))))  ; CPU flamegraph
(prof/profile {:event :alloc} (my-fn))                        ; allocations
(prof/profile-for 30)                                         ; whole process, 30s
(prof/generate-diffgraph 1 2 {})                              ; compare runs
(prof/serve-ui 8080)                                          ; browse results
```

## Key Features

- `profile`, `profile-for`, `start`/`stop`
- CPU, allocation, wall-clock, lock and hardware events
- Flamegraphs and diffgraphs with transforms, highlighting and denoising
- Attach to other JVMs by PID, or profile from startup
- Runs on Linux and macOS with a JDK. Not Babashka

## Using the Skill

```
Use the clojure-libraries:clj-async-profiler skill
```

Run the examples. They need the `clojure` CLI and a JDK, and bb drives a JVM:

```bash
bb examples.clj
```

## Learning Path

1. Setup, `profile`, reading flamegraphs
2. Event types, `start`/`stop`, diffgraphs, `serve-ui`
3. Transforms, external PIDs, startup and production profiling

## Resources

- https://github.com/clojure-goes-fast/clj-async-profiler
- https://clojure-goes-fast.com/kb/profiling/clj-async-profiler/
- https://github.com/async-profiler/async-profiler
