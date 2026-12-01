(ns hyperlith.impl.s3
  (:require [aleph.http :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.xml :as xml]
            [hyperlith.impl.crypto :as crypto])
  (:import [java.time Instant ZoneOffset ZonedDateTime Duration]
           [java.time.format DateTimeFormatter]))

(def s3-date-formatter
  (DateTimeFormatter/ofPattern "yyyyMMdd'T'HHmmss'Z'"))

(defn auth-headers
  [{:keys! [access-key secret-key region bucket url]} method path]
  (let [host      (str bucket"."region"."url)
        now       (.format (ZonedDateTime/now ZoneOffset/UTC)
                    s3-date-formatter)
        date      (subs now 0 8)
        scope     (str date "/" region "/s3/aws4_request")
        signed    "host;x-amz-content-sha256;x-amz-date"
        canonical (str/join "\n" [method path ""
                                  (str "host:" host)
                                  "x-amz-content-sha256:UNSIGNED-PAYLOAD"
                                  (str "x-amz-date:" now)
                                  "" signed "UNSIGNED-PAYLOAD"])
        to-sign   (str/join "\n" ["AWS4-HMAC-SHA256" now scope
                                  (crypto/hex (crypto/digest canonical))])
        signature (-> (.getBytes (str "AWS4" secret-key))
                    (crypto/hmac date)
                    (crypto/hmac region)
                    (crypto/hmac "s3")
                    (crypto/hmac "aws4_request")
                    (crypto/hmac to-sign)
                    crypto/hex)]
    {"x-amz-date"           now
     "x-amz-content-sha256" "UNSIGNED-PAYLOAD"
     "authorization"
     (str "AWS4-HMAC-SHA256 Credential=" access-key "/" scope
       ", SignedHeaders=" signed ", Signature=" signature)}))

(defn list-objects
  [{:keys! [region bucket url] :as opts} ]
  (->> @(http/get (str "https://"bucket"."region"."url "/")
          {:headers (auth-headers opts "GET" "/")})
    :body
    xml/parse))

(defn get-object
  [{:keys! [region bucket url] :as opts} src-path]
  @(http/get (str "https://"bucket"."region"."url src-path)
     {:headers (auth-headers opts "GET" src-path)}))

(defn put-object!
  "Send file to S3, does not retry, only handles files under 5GB."
  [{:keys! [region bucket url] :as opts} src-path dst-path]
  (let [file (io/file src-path)]
    @(http/put (str "https://"bucket"."region"."url dst-path)
       {:headers (assoc (auth-headers opts "PUT" dst-path)
                   "content-length" (.length file))
        ;; Note: when we pass aleph a file it streams it and does not
        ;; load the whole thing into memory.
        :body    file})))

(defn delete-object!
  [{:keys! [region bucket url] :as opts} dst-path]
  @(http/delete (str "https://"bucket"."region"."url dst-path)
     {:headers (auth-headers opts "DELETE" (str "/" dst-path))}))

(defn objects-older-than-30days [objects]
  (let [now (Instant/now)
        t30 (.minus now (Duration/ofDays 30))]
    (into []
      (comp
        (map :content)
        (map (fn [content]
               (filter (fn [{:keys [tag]}]  (#{:Key :LastModified} tag))
                 content)))
        (remove empty?)
        (map (fn [[{[k] :content} {[t] :content}]] [t k]))
        (filter (fn [[t _]] (.isBefore (Instant/parse t) t30))))
      (-> objects :content))))

(comment
  
  (require '[hyperlith.impl.env :as h])

  (def data
    (list-objects
      {:access-key (h/env :s3-access-key)
       :secret-key (h/env :s3-secret-key)
       :region     "nbg1"
       :bucket     "hyperlith"
       :url        "your-objectstorage.com"}))

  (->> data count)
  (->> data objects-older-than-30days count)

  (->> data
    objects-older-than-30days
    (run! (fn [[_ k]]
            (delete-object!
              {:access-key (h/env :s3-access-key)
               :secret-key (h/env :s3-secret-key)
               :region     "nbg1"
               :bucket     "hyperlith"
               :url        "your-objectstorage.com"}
              k))))

  (->> (get-object
        {:access-key (h/env :s3-access-key)
         :secret-key (h/env :s3-secret-key)
         :region     "nbg1"
         :bucket     "hyperlith"
         :url        "your-objectstorage.com"}
        "/.data/checkboxes/backups/2026-11-28T110901-database.db.zst")
    :body
    (spit "foobar.db.zst"))

  (-> (get-object
        {:access-key (h/env :s3-access-key)
         :secret-key (h/env :s3-secret-key)
         :region     "nbg1"
         :bucket     "hyperlith"
         :url        "your-objectstorage.com"}
        "/.data/checkboxes/backups/2026-11-28T110901-database.db.zst")
    :body
    (io/copy (io/file "foobar1.db.zst")))
  

  )
