(ns hyperlith.core
  (:refer-clojure :exclude [parse-long])
  (:require
   [hyperlith.core :as-alias h]
   [hyperlith.impl.app]
   [hyperlith.impl.assets]
   [hyperlith.impl.codec :as codec]
   [hyperlith.impl.crypto :as crypto]
   [hyperlith.impl.css]
   [hyperlith.impl.datastar :as ds]
   [hyperlith.impl.env]
   [hyperlith.impl.html :as html]
   [hyperlith.impl.json]
   [hyperlith.impl.namespaces :refer [import-vars]]
   [hyperlith.impl.trace]
   [hyperlith.impl.util :as u]))

(import-vars
  ;; APP
  [hyperlith.impl.app
   new-app!]
  ;; ENV
  [hyperlith.impl.env
   env]
  ;; UTIL
  [hyperlith.impl.util
   load-resource
   parse-long
   modulo-pick]
  ;; HTML
  [hyperlith.impl.html
   html->stream
   html->bytes-oneshot]
  ;; CRYPTO
  [hyperlith.impl.crypto
   new-uid
   digest]
  ;; DATASTAR
  [hyperlith.impl.datastar
   datastar
   datastar-source-map
   patch-signals
   execute-expr]
  ;; CSS
  [hyperlith.impl.css
   static-css
   --
   default-styles]
  ;; ASSETS
  [hyperlith.impl.assets
   in-memory-static-asset]
  ;; TRACE
  [hyperlith.impl.trace
   traces
   trace>
   traces-reset!]
  ;; CODEC
  [hyperlith.impl.codec
   url-query-string
   url-encode]
  ;; JSON
  [hyperlith.impl.json
   json->edn
   edn->json])

(defmacro defaction
  {:clj-kondo/lint-as 'clojure.core/defn}
  [sym opts args & body]
  (let [sym-fn (symbol (str sym "-fn"))]
    `(do (defn ~sym-fn ~args ~@body)
         (def ~sym
           (ds/action-handler (var ~sym-fn) ~opts)))))

(defmacro defview
  {:clj-kondo/lint-as 'clojure.core/defn}
  [sym opts args & body]
  (let [sym-fn (symbol (str sym "-fn"))]
    `(do (defn ~sym-fn ~args ~@body)
         (def ~sym
           (ds/view-handler (var ~sym-fn) ~opts)))))

(defmacro defc
  {:clj-kondo/lint-as 'clojure.core/defn}
  [sym args {:req! {k :key}} & body]
  `(defn ~sym ~args
     (html/->Component ~k (fn [] ~@body))))




