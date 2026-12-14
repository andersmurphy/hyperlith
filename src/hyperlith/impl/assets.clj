(ns hyperlith.impl.assets
  (:require [hyperlith.impl.crypto :as crypto]
            [hyperlith.impl.zstd :as zstd]))

(defn in-memory-static-asset
  [{:keys [body content-type compress?]}]
  (let [resp (cond-> {:status  200
                      :headers {"Cache-Control" "max-age=31536000, immutable"
                                "Content-Type"  content-type}
                      :body    body}
               compress? (update :body zstd/compress 19)
               compress? (assoc-in [:headers "Content-Encoding"] "zstd"))
        path (str "/" (crypto/base64 (crypto/digest body)))]
    {:routes {[:get path] (fn [_] resp)}
     :path   path}))


