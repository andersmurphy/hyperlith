(ns hyperlith.impl.app
  (:require
   [clojure.java.io :as io]
   [clojure.main :refer [repl-caught]]
   [hyperlith.core :as-alias h]
   [hyperlith.impl.assets]
   [hyperlith.impl.css]
   [hyperlith.impl.env]
   [hyperlith.impl.json]
   [hyperlith.impl.sqlite :as sqlite]
   [hyperlith.impl.trace])
  (:import
   (java.time LocalDateTime)
   (java.time.format DateTimeFormatter)
   (java.util ArrayList)
   (java.util.concurrent
     ConcurrentHashMap
     ExecutorService
     LinkedBlockingQueue)))

(let [fmt (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HHmmss")]
  (defn backup-file-path [app-name]
    (str ".data/" app-name "/backups/"
      (.format (LocalDateTime/now) fmt) "-database.db")))

(defn new-app! [{:keys! [batch-fn domain db routes name]}]
  (let [;; Ensure app data directories are created
        _               (do (.mkdirs (io/file (str ".data/" name)))
                            (.mkdirs (io/file (str ".data/" name "/backups"))))
        ;; Update db name to be match app directory
        db              (update db :name
                          (fn [db-name] (str ".data/" name "/" db-name)))
        q               (LinkedBlockingQueue/new)
        write-conn      (sqlite/new-write-conn! db)
        conns           (ConcurrentHashMap/newKeySet)
        dirty?          (atom false)
        backup-in-prog? (atom false)
        checkpoint!     (fn checkpoint! []
                          ;; Prevent checkpoints during backup
                          (when-not @backup-in-prog?
                            (sqlite/q write-conn
                              {:raw "PRAGMA wal_checkpoint(TRUNCATE)"})))]
    {:routes         routes
     :conns          conns
     :domain         domain
     :new-read-conn! (fn [in-component?]
                       (sqlite/new-read-conn! db in-component?))

     :checkpoint! checkpoint!

     :backup! (fn backup! [^ExecutorService backup-exec backup-fn]
                (when @dirty?
                  (checkpoint!)
                  (reset! backup-in-prog? true)
                  ;; Only this code is run asynchronously
                  (ExecutorService/.submit
                    backup-exec
                    ^Callable
                    (fn []
                      (try
                        ;; As long as no checkpoint happens during the
                        ;; backup the main db file will not change.
                        (let [file-name (backup-file-path name)]
                          (backup-fn (db :name) file-name)
                          (reset! dirty? false))
                        (catch Throwable t
                          (repl-caught t)
                          (println "WARNING: backup failed."))
                        (finally (reset! backup-in-prog? false)))))))

     :batch! (fn batch! []
               (let [batch (ArrayList/new)]
                 (.drainTo q batch)
                 (when-not (ArrayList/.isEmpty batch)
                   (reset! dirty? true))
                 (batch-fn {:db write-conn :conns conns} (seq batch))))

     :tx! (fn tx! [thunk] (LinkedBlockingQueue/.offer q thunk))}))
