#!/usr/bin/env bb

;; clj-java-decompiler examples
;; Run with: bb examples.clj
;;
;; clj-java-decompiler needs the real Clojure compiler, so it cannot run inside
;; Babashka. This script uses babashka.process to launch a JVM via the
;; `clojure` CLI and evaluates the examples there.
;; Requires: clojure CLI and a JDK.

(ns examples
  (:require [babashka.process :refer [shell]]))

(def deps
  "{:deps {com.clojure-goes-fast/clj-java-decompiler {:mvn/version \"0.3.7\"}}}")

(def jvm-code
  '(do
     (require '[clj-java-decompiler.core :as d :refer [decompile disassemble]])

     (defn section [s] (println (str "\n=== " s " ===")))

     (defn check [label src re]
       (println (format "%-45s %s" label (if (re-find re src) "OK" "MISSING")))
       (when-not (re-find re src)
         (println src)
         (System/exit 1)))

     (section "1. decompile an anonymous fn")
     (decompile (fn [] (println "Hello, decompiler!")))

     (section "2. disassemble to bytecode")
     (disassemble (fn [x] (inc x)))

     (section "3. checks (captured with with-out-str)")

     (check "reflection without hint"
            (with-out-str (decompile (fn [s] (.length s))))
            #"Reflector\.invoke")

     (check "no reflection with ^String hint"
            (with-out-str (decompile (fn [^String s] (.length s))))
            #"\(\(String\)s\)\.length\(\)")

     (check "boxed math without hints"
            (with-out-str (decompile (defn add [a b] (+ a b))))
            #"invokeStatic\(final Object a, final Object b\)")

     (check "primitive math with ^long hints"
            (with-out-str (decompile (defn sum ^long [^long a ^long b] (+ a b))))
            #"public static long invokeStatic\(final long")

     (check "primitive loop locals"
            (with-out-str (decompile (loop [i 0 acc 0]
                                       (if (< i 10) (recur (inc i) (+ acc i)) acc))))
            #"long acc = 0L")

     (defn helper [x] x)

     (check "Var call without direct linking"
            (with-out-str (decompile (defn caller [] (helper 1))))
            #"__user_helper\.invoke")

     (check "static call with direct linking"
            (with-out-str
              (binding [*compiler-options* {:direct-linking true}]
                (decompile (defn caller [] (helper 1)))))
            #"user\$helper\.invokeStatic")

     (check "locals clearing when re-enabled"
            (with-out-str
              (binding [*compiler-options* {:disable-locals-clearing false}]
                (decompile (defn lc [a] (let [b (inc a)] (str b b))))))
            #"= null;")

     (check "reify implements interface"
            (with-out-str (decompile (fn [] (reify Runnable (run [_] nil)))))
            #"implements Runnable")

     (check "decompile-form with :bytecode"
            (with-out-str (d/decompile-form {:decompiler :bytecode} '(fn [a] a)))
            #"areturn")

     (reset! d/postprocessing-enabled false)
     (check "raw output with postprocessing off"
            (with-out-str (decompile (defn caller2 [] (helper 1))))
            #"const__0")
     (reset! d/postprocessing-enabled true)

     (section "4. decompile evaluates the form")
     (decompile (defn defined-by-decompile [] :ok))
     (check "defn is defined in current ns"
            (str (defined-by-decompile))
            #":ok")

     (section "5. compile errors")
     (try
       (decompile (fn [] (undefined-sym)))
       (catch clojure.lang.Compiler$CompilerException e
         (println "Caught CompilerException:" (ex-message e))))

     (println "\nAll examples passed.")
     (shutdown-agents)))

(println "Launching JVM with clj-java-decompiler...")
(let [;; *print-meta* keeps type hints (^String, ^long) in the printed code
      code (binding [*print-meta* true] (pr-str jvm-code))
      {:keys [exit]} (shell {:continue true} "clojure" "-Sdeps" deps "-M" "-e" code)]
  (System/exit exit))
