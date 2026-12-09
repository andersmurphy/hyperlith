(ns hyperlith.impl.session
  (:require [hyperlith.impl.crypto :as crypto]
            [hyperlith.core :as-alias h]))

(defn get-sid [req]
  (try ;; In case we get garbage
    (some->> ((:headers req) "cookie")
      (re-find #"(?:^|;\s*)__Host-sid=([^;]+)")
      second)
    (catch Throwable _)))

(defn session-cookie [sid]
  (str "__Host-sid=" sid "; Path=/; Secure; HttpOnly; SameSite=None; Partitioned"))

(def tabid-js
  ;; Higher collision risk is acceptable here as it only needs to be
  ;; unique against a given users other tabs.
  "self.crypto.randomUUID().substring(0,8)")

(defn wrap-session
  [handler]
  (fn [req]
    (let [body  (:body req)
          sid   (get-sid req)
          tabid (:tabid body)]
      (cond
        ;; If user has sid and is same origin.
        (and sid
          (or ;; :get is considered safe
            (= (:request-method req) :get)
            ;; Browsers that don't support Sec-Fetch-Site are considered
            ;; unsafe and are not allowed to make anything other than
            ;; get requests.
            (and (= (count tabid) 8) ;; valid tabid
              (= (get-in req [:headers "sec-fetch-site"]) "same-origin"))))
        (handler (assoc req ::h/sid sid ::h/tabid tabid))

        ;; :get request and user does not have session we create one
        (= (:request-method req) :get)
        (let [new-sid (or sid (crypto/random-unguessable-uid))]
          (-> (handler (assoc req ::h/sid new-sid ::h/tabid tabid))
            (assoc-in [:headers "Set-Cookie"]
              ;; These cookies won't be set on local host on chrome/safari
              ;; as it's using secure needs to be true and local host
              ;; does not have HTTPS. SameSite is set to lax as it
              ;; allows the same cookie session to be used following a
              ;; link from another site.
              [(session-cookie new-sid)])))

        ;; Not a :get request and user does not have session we 403
        ;; Note: If the updates SSE connection is a not a :get then this
        ;; will close the connection until the user reloads the page.
        :else
        {:status 403}))))




