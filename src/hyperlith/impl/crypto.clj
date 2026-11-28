(ns hyperlith.impl.crypto
  (:import [java.security SecureRandom]
           [java.security MessageDigest]
           [java.util Base64 Base64$Encoder]
           [java.util HexFormat]
           [javax.crypto Mac]
           [javax.crypto.spec SecretKeySpec]))

(def ^SecureRandom secure-random
  (SecureRandom/new))

(def ^Base64$Encoder base64-encoder
  (.withoutPadding (Base64/getUrlEncoder)))

(defn base64 [^byte/1 b]
  (.encodeToString base64-encoder b))

(defn hex [^byte/1 b] (.formatHex (HexFormat/of) b))

(defn random-unguessable-uid
  "URL-safe base64-encoded 160-bit (20 byte) random value. Speed
  is similar random-uuid.
  See: https://neilmadden.blog/2018/08/30/moving-away-from-uuids/"
  []
  (let [buffer (byte-array 20)]
    (.nextBytes secure-random buffer)
    (base64 buffer)))

(def new-uid
  "Allows uid implementation to be changed if need be."
  random-unguessable-uid)

(defn digest
  [data]
  (let [^byte/1 bytes (if (bytes? data)
                        data
                        (String/.getBytes (str data)))]
    (-> (doto (MessageDigest/getInstance "SHA256")
          (MessageDigest/.update bytes))
      (MessageDigest/.digest))))

(defn hmac [^bytes k ^String s]
  (-> (doto (Mac/getInstance "HmacSHA256")
        (.init (SecretKeySpec. k "HmacSHA256")))
    (.doFinal (.getBytes s))))
