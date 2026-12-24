(defproject luminus "0.1.0-SNAPSHOT"

  :dependencies [[luminus/lein-template "4.52"]
                 [ch.qos.logback/logback-classic "1.6.10"]
                 [cheshire "6.2.1"]
                 [clojure.java-time "1.4.3"]
                 [cprop "0.1.21"]
                 [expound "0.9.0"]
                 [funcool/struct "1.4.0"]
                 [luminus-jetty "0.2.3"]
                 [luminus-transit "0.1.6"]
                 [luminus/ring-ttl-session "0.3.3"]
                 [markdown-clj "1.12.17"]
                 [metosin/muuntaja "0.6.12"]
                 [metosin/reitit "0.10.1"]
                 [metosin/ring-http-response "0.9.5"]
                 [mount "0.1.24"]
                 [nrepl "1.7.0"]
                 [org.clojure/clojure "1.12.8"]
                 [org.clojure/tools.logging "1.3.2"]
                 [org.clojure/tools.cli "1.4.256"]
                 [org.webjars.npm/bulma "1.0.4"]
                 [org.webjars.npm/material-icons "1.13.2"]
                 [org.webjars/webjars-locator "0.52"]
                 [ring-webjars "0.3.1"]
                 [ring/ring-core "1.15.6"]
                 [ring/ring-defaults "0.7.1"]
                 [com.fasterxml.jackson.core/jackson-core "2.23.1"]
                 [com.fasterxml.jackson.core/jackson-databind "2.23.1"]]

  :min-lein-version "2.0.0"
  
  :source-paths ["src/clj"]
  :test-paths ["test/clj"]
  :resource-paths ["resources"]
  :target-path "target/%s/"
  :main ^:skip-aot luminus.core

  :plugins [] 

  :profiles
  {:uberjar {:omit-source true
             :aot :all
             :uberjar-name "luminus.jar"
             :source-paths ["env/prod/clj" ]
             :resource-paths ["env/prod/resources"]}

   :dev           [:project/dev :profiles/dev]
   :test          [:project/dev :project/test :profiles/test]

   :project/dev  {:jvm-opts ["-Dconf=dev-config.edn" ]
                  :dependencies [[pjstadig/humane-test-output "0.11.0"]
                                 [prone "2021-04-23"]
                                 [ring/ring-devel "1.15.6"]
                                 [ring/ring-mock "0.6.2"]]
                  :plugins      [[com.jakemccrary/lein-test-refresh "0.26.0"]
                                 [jonase/eastwood "1.4.3"]] 
                  
                  :source-paths ["env/dev/clj" ]
                  :resource-paths ["env/dev/resources"]
                  :repl-options {:init-ns user
                                 :timeout 120000}
                  :injections [(require 'pjstadig.humane-test-output)
                               (pjstadig.humane-test-output/activate!)]}
   :project/test {:jvm-opts ["-Dconf=test-config.edn" ]
                  :resource-paths ["env/test/resources"] }
   :profiles/dev {}
   :profiles/test {}})
