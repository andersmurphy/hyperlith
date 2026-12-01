(ns hyperlith.impl.util
  (:refer-clojure :exclude [merge parse-long])
  (:require [clojure.java.io :as io])
  (:import (java.io InputStream)))

(defn assoc-conj
  "Associate a key with a value in a map. If the key already exists in the map,
  a vector of values is associated with the key."
  [map key val]
  (assoc map key
    (if-let [cur (get map key)]
      (if (vector? cur)
        (conj cur val)
        [cur val])
      val)))

(defn parse-long ^long
  ([x]
   (parse-long x nil))
  ([x default]
   (if (string? x) (Long/parseLong x) default)))

(defn resource->bytes [resource]
  (-> resource io/input-stream InputStream/.readAllBytes))

(defmacro load-resource
  "Fails at compile time if resource doesn't exists."
  [path]
  (let [res (io/resource path)]
    (assert res (str path " not found."))
    `(resource->bytes (io/resource ~path))))

(defn fast-merge [m1 m2]
  (reduce-kv assoc (or m1 {}) m2))

(defn modulo-pick
  "Given a coll and a value x. Returns a random value from coll.
  Always returns the same value for a given coll and value."
  [coll x]
  (-> (hash x) (mod (count coll)) coll))

(defn stats [xs]
  (let [s (vec (sort xs))
        p #(nth s (int (* % (dec (count s)) 0.01)))]
    (array-map
      :n   (count s)
      :p50 (p 50)
      :p95 (p 95)
      :p99 (p 99)
      :max (peek s))))

(defmacro while-some
  {:clj-kondo/lint-as 'clojure.core/let}
  [bindings & body]
  `(loop []
     (when-some ~bindings
       ~@body
       (recur))))

(defmacro retry [max-retries & forms]
  (if (zero? max-retries)
    `(do ~@forms)
    `(try
       ~@forms
       (catch Throwable _#
         (retry ~(dec max-retries) ~@forms)))))
