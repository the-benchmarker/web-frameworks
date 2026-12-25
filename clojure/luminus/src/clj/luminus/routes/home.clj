(ns luminus.routes.home
  (:require [luminus.routes.benchmark :as benchmark]))

(defn home-routes []
  [""
   ["/" {:get benchmark/home-page}]
   ["/user" {:post benchmark/create-user}]
   ["/user/:id" {:get benchmark/get-user}]
   ["/serialization" {:get benchmark/serialization}]
   ["/deserialization" {:post benchmark/deserialization}]
   ["/upload" {:post benchmark/upload}]])
