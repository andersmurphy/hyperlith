(ns hyperlith.server
  (:require
   [aleph.http :as http]
   [clojure.main :refer [repl-caught]]
   [hyperlith.core :as-alias h]
   [hyperlith.impl.app :as app]
   [hyperlith.impl.blocker :refer [wrap-blocker]]
   [hyperlith.impl.cache :as cache]
   [hyperlith.impl.headers :refer [wrap-response-headers]]
   [hyperlith.impl.json :refer [wrap-parse-json-body]]
   [hyperlith.impl.lane-context :as lc]
   [hyperlith.impl.params :refer [wrap-query-params]]
   [hyperlith.impl.router :as router]
   [hyperlith.impl.session :refer [wrap-session]]
   [hyperlith.impl.sqlite :as sqlite]
   [hyperlith.impl.util :as u]
   [manifold.deferred :as d]
   [manifold.stream :as s]
   [ol.clave.ext.aleph :as clave-aleph])
  (:import
   (hyperlith.impl.lane_context LaneCtx)
   (java.net ServerSocket)
   [java.nio ByteBuffer]
   (java.util Collection)
   (java.util.concurrent
     CyclicBarrier
     Executors)
   (java.util.concurrent.atomic AtomicInteger)
   (manifold.stream.core IEventSink)))

(def stub-stream
  (reify IEventSink
    (put      [_ _ _]     (d/success-deferred true))
    (put      [_ _ _ _ _] (d/success-deferred true))
    (isClosed [_] false)
    (markClosed [_] nil)
    (onClosed   [_ _] nil)))

(defn throw-if-port-in-use! [port]
  (try
    (with-open [_ (ServerSocket. port)])
    (catch Throwable _
      (throw
        (ex-info
          (str "Port "port
            " already in use! Server might already be running!")
          {:port port})))))

(defn wrap-error [handler]
  (fn [req]
    (try
      (handler req)
      (catch Throwable t
        (repl-caught t)
        {:status 500}))))

(defn- init-render-lanes
  [{:keys! [render-pool-size apps render-buffer-size
            start-b done-b render-batch render-cursor fragment-cache]}]
  (->> (range render-pool-size)
    (mapv (fn [_]
            (let [in-component? (volatile! nil)
                  lane-ctx      ^LaneCtx
                  (lc/new-lane-ctx
                    {:in-component?  in-component?
                     :dbs            (into {}
                                       (map (fn [app]
                                              [(app :domain)
                                               ((app :new-read-conn!)
                                                in-component?)]))
                                       apps)
                     :html-dst-buf   (ByteBuffer/allocateDirect
                                       render-buffer-size)
                     :fragment-cache fragment-cache})]
              (-> (Thread.
                    ^Runnable
                    (bound-fn* ;; binding conveyance
                      (fn render-thread []
                        (while (not (Thread/interrupted))
                          (.await ^CyclicBarrier start-b)
                          (let [dbs   (vals (.dbs lane-ctx))
                                batch ^java.lang.Object/1 @render-batch
                                n     (alength batch)]
                            (run! sqlite/start-read-tx dbs)
                            (loop []
                              ;; Cool thing here is we can change the step
                              ;; so take 4 or 8 items instead of 1. Renders
                              ;; would have to be sub very fast for this to
                              ;; matter, potentially if you're work skipping.
                              (let [i (AtomicInteger/.getAndIncrement
                                        render-cursor)]
                                (when (< i n)
                                  ((aget batch i) lane-ctx)
                                  (recur))))
                            (run! sqlite/end-read-tx dbs))
                          (.await ^CyclicBarrier done-b)))))
                Thread/.start)
              lane-ctx)))))

(defn start-loop!
  [{:keys! [tick-ms render-pool-size fragment-cache-size apps backup-fn]
    :as    m}]
  (let [overruns      (atom [])
        ;; This will fire all tick based triggers on a new deploy
        tick-counter  (volatile! 0)
        start-b       (CyclicBarrier/new (inc render-pool-size))
        done-b        (CyclicBarrier/new (inc render-pool-size))
        render-batch  (volatile! (object-array 0))
        render-cursor (AtomicInteger. 0)
        backup-exec   (Executors/newSingleThreadExecutor)
        cache         (cache/init
                        {:max-weight fragment-cache-size
                         :weigher    (fn [_k ^bytes v] (alength v))
                         ;; Disable Caffeine's background maintenance we will
                         ;; run it manually every tick.
                         :executor
                         (reify java.util.concurrent.Executor
                           (execute [_ _task] nil))})
        ;; Create writers before lanes
        _             (init-render-lanes
                          (assoc m
                            :apps apps
                            :render-batch  render-batch
                            :render-cursor render-cursor
                            :start-b start-b
                            :done-b  done-b
                            :fragment-cache cache))
        t
        (Thread.
          ^Runnable
          (bound-fn* ;; binding conveyance
            (fn loop-thread []
              ;; pipeline ignition
              (.await ^CyclicBarrier start-b)
              (while (not (Thread/interrupted))
                (let [next-tick (+ (System/currentTimeMillis)
                                  tick-ms)]
                  (run! (fn [app] (try ((app :batch!))
                                       (catch Throwable t
                                         (repl-caught t)
                                         (flush))))
                    apps)
                  ;; Wait until all renders complete
                  (.await ^CyclicBarrier done-b)
                  ;; Cache maintenance while no renders are running
                  (cache/clean-up! cache)
                  ;; Checkpoint every X ticks
                  (when (zero? (mod @tick-counter 100))
                    (run! (fn [app] ((app :checkpoint!))) apps))
                  ;; Backup every X ticks
                  (when (zero? (mod @tick-counter (* 15 60 10)))
                    (run! (fn [app] ((app :backup!) backup-exec backup-fn))
                      apps))
                  ;; render queue
                  (vreset! render-batch
                    (.toArray ^Collection (into [] (mapcat :conns) apps)))
                  (AtomicInteger/.set render-cursor 0)
                  ;; Start pipeline (renders + writer)
                  (.await ^CyclicBarrier start-b)
                  ;; Update tick counter
                  (vswap! tick-counter inc)
                  (let [sleep-time-ms
                        (- next-tick (System/currentTimeMillis))]
                    (when (< sleep-time-ms 0)
                      ;; log overrun
                      (when (= @overruns [])
                        (Thread/startVirtualThread
                          (fn [] (Thread/sleep 20000)
                            (println "WARNING: tick overrun")
                            (println (u/stats @overruns))
                            (reset! overruns []))))
                      (swap! overruns conj
                        (- tick-ms sleep-time-ms)))
                    (when (> sleep-time-ms 0)
                      (when (not (= @overruns []))
                        (swap! overruns conj tick-ms))
                      (Thread/sleep ^long sleep-time-ms))))))))
        _             (Thread/.start t)]
    nil))

(defn start-server!
  [{:keys [port tick-ms
           email mode render-pool-size render-buffer-size
           fragment-cache-size apps csp-overrides backup-fn]
    :or   {port                8080
           tick-ms             100
           render-pool-size    (Runtime/.availableProcessors
                                 (Runtime/getRuntime))
           render-buffer-size  (* 32 16384)
           fragment-cache-size (* 512 1024 1024)
           backup-fn           (fn [_ _] nil)}}]
  (assert (#{:test :dev :prod} mode))
  (let [port      (if (= mode :prod) 443 port)
        stream-fn (if (= mode :test)
                    (fn strem-fn-stub [] stub-stream)
                    (fn stream-fn [] (s/stream 0 nil)))
        _         (throw-if-port-in-use! port)
        apps      (mapv app/new-app! apps)
        _         (start-loop!
                    {:render-pool-size    render-pool-size
                     :render-buffer-size  render-buffer-size
                     :fragment-cache-size fragment-cache-size
                     :apps                apps
                     :tick-ms             tick-ms
                     :backup-fn           backup-fn})
        wrap-ctx  (fn [handler]
                    (fn [req]
                      (handler (assoc req ::h/stream-fn stream-fn))))
        ;; Middleware make for messy error stacks.
        router    (-> (router/router apps mode)
                    wrap-ctx
                    ;; Wrap error here because req params/body/session
                    ;; have been handled (and provide useful context).
                    wrap-error
                    ;; The handlers after this point do not throw errors
                    ;; are robust/lenient.
                    wrap-query-params
                    wrap-session
                    wrap-parse-json-body
                    wrap-blocker
                    (wrap-response-headers csp-overrides))
        config    {:executor              (Executors/newVirtualThreadPerTaskExecutor)
                   :port                  port
                   ;; Actions payloads are small
                   :max-request-body-size 4096
                   :request-buffer-size   4096}]
    (case mode
      :test nil
      :prod (clave-aleph/start-server router
              (merge
                config
                {:http-versions             [:http2 :http1]
                 ::clave-aleph/http-options {:port 80}
                 ::clave-aleph/config
                 {:domains (mapv :domain apps)
                  :issuers
                  [{:directory-url
                    "https://acme-v02.api.letsencrypt.org/directory"
                    :email email}]}}))
      :dev  (http/start-server router config))
    {::h/wrapped-router router
     ::h/apps           apps}))
