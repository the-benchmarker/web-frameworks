(defproject the-benchmarker-http-kit "0.1.0-SNAPSHOT"
  :dependencies [[org.clojure/clojure "1.12.8"]
                 [http-kit "2.9.0"]
                 [metosin/reitit-ring "0.11.0"]
                 [ring/ring-core "1.15.6"]
                 [com.fasterxml.jackson.core/jackson-databind "2.23.1"]]
  :min-lein-version "2.0.0"
  :uberjar-name "http-kit.jar"
  :target-path "target/%s/"
  :aot :all
  :main the-benchmarker-http-kit.server)
