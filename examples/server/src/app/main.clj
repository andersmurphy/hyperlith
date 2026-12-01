(ns app.main
  (:gen-class)
  (:require
   [billion-cells.main :as cells]
   [billion-checkboxes.main :as boxes]
   [clojure.java.shell :as shell]
   [game-of-life.main :as gol]
   [hyperlith.core :as h]
   [hyperlith.server :as server]
   [hyperlith.impl.sqlite :as d]
   [hyperlith.impl.s3 :as s3]
   [hyperlith.impl.util :as u]))

(defonce app_ (atom nil))

(defn start-app! [& {:keys [mode]}]
  (reset! app_
    (server/start-server!
      {:apps               [boxes/app cells/app gol/app]
       :tick-ms            100
       :render-buffer-size (* 64 16384)
       :email              (h/env :email)
       :mode               mode
       :csp-overrides
       {:frame-ancestors ["'none'" "https://andersmurphy.com"]}
       :backup-fn
       (fn [db-name output-name]
         (let [output-name (str output-name ".zst")]
           (shell/sh "zstd" "-3" "-T1" "-q" db-name
             "-o" output-name)
           (when (= mode :prod)
             (u/retry 3
               (s3/put-object!
                 {:access-key (h/env :s3-access-key)
                  :secret-key (h/env :s3-secret-key)
                  :region     "nbg1"
                  :bucket     "hyperlith"
                  :url        "your-objectstorage.com"}
                 output-name
                 (str "/" output-name))))
           (shell/sh "rm" output-name)))})))

(defn -main [& args]
  (start-app! :mode (or (keyword (first args)) :prod)))

(comment
  (do (start-app! :mode :dev) nil)
  
  ;; (clojure.java.browse/browse-url "http://example.andersmurphy.com.localhost:8080/")
  
  ;; (clojure.java.browse/browse-url "http://cells.andersmurphy.com.localhost:8080/")
  
  ;; (clojure.java.browse/browse-url "http://checkboxes.andersmurphy.com.localhost:8080/")

  ,)

(comment ;; Profiling
  (require '[clj-async-profiler.core :as prof])

  (prof/start {:event :alloc})
  (prof/start)
  (prof/stop)
  (prof/serve-ui 7777)
  ;; (clojure.java.browse/browse-url "http://localhost:7777/")
  )

(comment ;; stubbed load testing

  (def stub-router
    (@app_ ::h/wrapped-router))

  (mapv #(-> % :conns count) (@app_ ::h/apps))

  (defn edn->json-stream [edn]
    (java.io.ByteArrayInputStream.
      (String/.getBytes (h/edn->json edn) "UTF-8")))

  (dotimes [i 5000]
    (stub-router
      {:request-method :post
       :uri            "/"
       :headers        {"host"            "checkboxes.andersmurphy.com"
                        "content-type"    "application/json"
                        "accept-encoding" "zstd"
                        "sec-fetch-site"  "same-origin"
                        "cookie"          (str "__Host-sid=" "test-user-" i)}
       :body           (edn->json-stream {"tabid" "7dc673ca"})}))

  (do
    (dotimes [_ 100000]
      (stub-router
        {:host           "checkboxes.andersmurphy.com"
         :request-method :post
         :uri            "/t_rqnpSL_NvK8EJhoBwkc6TNJ4VsLi1Fs"
         :headers        {"host"            "checkboxes.andersmurphy.com"
                          "content-type"    "application/json"
                          "accept-encoding" "zstd"
                          "sec-fetch-site"  "same-origin"
                          "cookie"          "__Host-sid=test-user-1"}
         :body           (edn->json-stream
                           {"tabid"    "7dc673ca"
                            "targetid" (str (rand-int 255))
                            "parentid" (str (rand-int 1000))})}))
    (println "Done"))

  (def tx! (get-in @app_ [::h/apps 0 :tx!]))

  ;; simulate slow TX
  (do (dotimes [_ 300]
        (tx! (fn [_ _] (Thread/sleep 90)))
        (Thread/sleep 101))
      (println "Done")))

(comment
  (def tx! (get-in @app_ [::h/apps 2 :tx!]))
  
  (tx!
    (fn [db _]
      (d/q db '{select [data] from chunk where [= id 1]}
        (fn [stmt]
          (binding [*print-length* nil]
            (clojure.pprint/pprint
              (d/any stmt 0)))))))
  )

(comment
  (.. java.lang.management.ManagementFactory getRuntimeMXBean getInputArguments)
  )
