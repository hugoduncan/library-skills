# clj-java-decompiler

Decompiles Clojure forms from the REPL into the Java source or JVM bytecode the compiler generates for them. Use it to find reflection, boxing, missing primitive math and Var indirection, and to see what interop forms compile to.

## Quick Start

```clojure
;; deps.edn alias
{:aliases {:dev {:extra-deps {com.clojure-goes-fast/clj-java-decompiler {:mvn/version "0.3.7"}}}}}
```

```clojure
(require '[clj-java-decompiler.core :refer [decompile disassemble]])

(decompile (fn [s] (.length s)))            ; Reflector.invoke... → add a hint
(decompile (defn sum ^long [^long a ^long b] (+ a b)))  ; primitive invokeStatic
(disassemble (fn [x] (inc x)))              ; javap-style bytecode

(binding [*compiler-options* {:direct-linking true}]
  (decompile (defn caller [] (helper 1))))  ; user$helper.invokeStatic(...)
```

The form is compiled **and evaluated**, so `defn` defines the var.

## Key Features

- `decompile` (Java via Procyon), `disassemble` (bytecode), `decompile-form`
- Respects `*compiler-options*`; locals clearing off by default
- Readable post-processed output
- Clojure 1.10+, JDK 8+. JVM only, not Babashka

## Using the Skill

```
Use the clojure-libraries:clj-java-decompiler skill
```

Run the examples. They need the `clojure` CLI and a JDK, and bb drives a JVM:

```bash
bb examples.clj
```

## Learning Path

1. `decompile`, `disassemble`, reading the output
2. Reflection, boxing, primitive loops, direct linking
3. `decompile-form`, compiler options, interop codegen

## Resources

- https://github.com/clojure-goes-fast/clj-java-decompiler
- https://clojure-goes-fast.com/blog/introspection-tools-java-decompilers/
- https://github.com/bsless/clj-decompiler.el
