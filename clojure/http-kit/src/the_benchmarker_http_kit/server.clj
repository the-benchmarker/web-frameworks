(ns the-benchmarker-http-kit.server
  (:gen-class)
  (:require [clojure.string :as str]
            [org.httpkit.server :as http-kit]
            [reitit.ring :as ring]
            [ring.middleware.multipart-params :as multipart]
            [ring.middleware.multipart-params.byte-array :as byte-array]
            [ring.util.codec :as codec])
  (:import [com.fasterxml.jackson.databind DeserializationFeature ObjectMapper]
           [java.io InputStream]
           [java.security MessageDigest]
           [java.util List Map]))

(def ^ObjectMapper mapper
  (doto (ObjectMapper.)
    (.configure DeserializationFeature/USE_BIG_DECIMAL_FOR_FLOATS true)
    (.configure DeserializationFeature/FAIL_ON_TRAILING_TOKENS true)))

(def empty-response {:status 200 :body ""})
(def bad-request {:status 400 :body ""})
(def unsupported-media {:status 415 :body ""})

(defn json-response [value]
  {:status 200
   :headers {"Content-Type" "application/json"}
   :body (.writeValueAsString mapper value)})

(defn home-page [_] empty-response)
(defn create-user [_] empty-response)

(defn get-user [request]
  (let [id (get-in request [:path-params :id])]
    (if (and (string? id) (re-matches #"[0-9]{8}" id))
      (json-response {"id" id})
      bad-request)))

(defn serialization [request]
  (let [pairs (str/split (or (:query-string request) "") #"&" -1)
        [key value] (when (= 1 (count pairs)) (str/split (first pairs) #"=" 2))
        key (when key (codec/form-decode-str key))
        value (when value (codec/form-decode-str value))]
    (if (and (= "seed" key) value (re-matches #"[a-z]{8}" value))
      (json-response (mapv (fn [_] {"seed" value}) (range 100)))
      bad-request)))

(defn media-type [request]
  (-> (get-in request [:headers "content-type"] "")
      (str/split #";" 2)
      first
      str/trim
      str/lower-case))

(defn json-media-type? [type]
  (or (contains? #{"application/json" "application/jsonrequest" "text/x-json"} type)
      (boolean (re-matches #"[^/\s]+/[^/\s]+\+json" type))))

(defn valid-id? [id]
  (and (number? id) (<= 0 id 1000000) (== id (bigint id))))

(defn deserialization [request]
  (cond
    (not (json-media-type? (media-type request))) unsupported-media
    (seq (:query-string request)) bad-request
    :else
    (try
      (let [^InputStream body (:body request)
            ^Map object (.readValue mapper body Map)
            items (when object (.get object "items"))]
        (if (and (instance? List items)
                 (= 100 (count items))
                 (every? #(and (instance? Map %) (valid-id? (.get ^Map % "id"))) items))
          (json-response {"count" 100
                          "checksum" (reduce + 0 (map #(long (.get ^Map % "id")) items))})
          bad-request))
      (catch Exception _ bad-request))))

(defn valid-boundary? [content-type]
  (when-let [[_ quoted token]
             (re-find #"(?i)(?:^|;)\s*boundary\s*=\s*(?:\"([^\"]*)\"|([^\s;]+))(?=\s*(?:;|$))"
                      content-type)]
    (let [boundary (or quoted token)]
      (and (<= 1 (count boundary) 70)
           (re-matches #"[0-9A-Za-z'()+_,./:=? -]*[0-9A-Za-z'()+_,./:=?-]" boundary)
           (or quoted (re-matches #"[!#$%&'*+\-.^_`|~0-9A-Za-z]+" boundary))))))

(defn upload [request]
  (cond
    (not= "multipart/form-data" (media-type request)) unsupported-media
    (not (valid-boundary? (get-in request [:headers "content-type"] ""))) bad-request
    :else
    (try
      (let [params (multipart/parse-multipart-params request {:store (byte-array/byte-array-store)})
            value (get params "file")
            parts (cond (vector? value) value (nil? value) [] :else [value])
            parts (remove #(and (map? %) (= "" (:filename %))) parts)
            file (first parts)]
        (if (and (= 1 (count parts)) (map? file) (seq (:filename file)))
          (let [^bytes data (:bytes file)
                size (alength data)
                hash (.digest (MessageDigest/getInstance "SHA-256") data)]
            (json-response {"first_byte" (when (pos? size) (bit-and 0xff (aget data 0)))
                            "last_byte" (when (pos? size) (bit-and 0xff (aget data (dec size))))
                            "checksum" (apply str (map #(format "%02x" (bit-and 0xff %)) hash))}))
          bad-request))
      (catch Exception _ bad-request))))

(def app
  (ring/ring-handler
   (ring/router
    [["/" {:get home-page}]
     ["/user" {:post create-user}]
     ["/user/:id" {:get get-user}]
     ["/serialization" {:get serialization}]
     ["/deserialization" {:post deserialization}]
     ["/upload" {:post upload}]])
   (ring/create-default-handler)))

(defn -main [& _]
  (http-kit/run-server app {:ip "0.0.0.0" :port 3000
                            :error-logger (fn [_ _] nil)
                            :warn-logger (fn [_ _] nil)
                            :event-logger (fn [_] nil)}))
