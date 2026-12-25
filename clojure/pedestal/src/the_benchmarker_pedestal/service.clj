(ns the-benchmarker-pedestal.service
  (:require [io.pedestal.http :as http]
            [the-benchmarker-pedestal.benchmark :as benchmark]))

(def common-interceptors [http/html-body])

(def routes #{["/" :get (conj common-interceptors `benchmark/home-page)]
              ["/user" :post (conj common-interceptors `benchmark/create-user)]
              ["/user/:id" :get (conj common-interceptors `benchmark/get-user)]
              ["/serialization" :get (conj common-interceptors `benchmark/serialization)]
              ["/deserialization" :post (conj common-interceptors `benchmark/deserialization)]
              ["/upload" :post (conj common-interceptors `benchmark/upload)]})

(def service {:env :prod
              ::http/request-logger nil
              ::http/routes routes
              ::http/resource-path "/public"
              ::http/type :jetty
              ::http/port 3000
              ::http/host "0.0.0.0"
              ::http/container-options {:h2c? true
                                        :h2? false
                                        :ssl? false}})
