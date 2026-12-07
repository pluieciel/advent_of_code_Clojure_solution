(defproject advent-of-code-2024 "0.1.0-SNAPSHOT"
  :dependencies [[org.clojure/clojure "1.12.0"]
                 [org.clojure/math.combinatorics "0.3.0"]
                 [org.clojure/core.logic "1.1.0"]
                 [org.clojure/core.async "1.5.648"]
                 [org.flatland/ordered "1.5.9"]
                 [org.clojure/data.priority-map "1.2.0"]
                 ;[org.ojalgo/ojalgo "53.0.0"]
                 ;[org.clojure/data.finger-tree "0.1.0"]
                 [net.mikera/core.matrix "0.62.0"]
                 [tools.aqua/z3-turnkey "4.14.0"]
                 ]
  :jvm-opts ["-Xss1000000k"])