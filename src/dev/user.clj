(ns user
  (:require
    [app.datahike.development] ; Part of instructions
    [clojure.spec.alpha :as s]
    [clojure.tools.namespace.repl
     :as tools-ns
     :refer [disable-reload! refresh clear set-refresh-dirs]]
    [expound.alpha :as expound]
    [taoensso.timbre :as log]
    [mount.core :as mount]
    ;; this is the top-level dependent component...mount will find the rest via ns requires. 
    [app.components.server :refer [http-server]]))

;;; If you get stuck do: (clojure.tools.namespace.repl/refresh)

;;; Change the default output of spec to be more readable
(alter-var-root #'s/*explain-out* (constantly expound/printer))

;; ==================== SERVER ====================
(set-refresh-dirs "src/app") ; put as many as you need here

(defn start
  "Start the web server"
  []
  (mount/start))

(defn stop
  "Stop the web server"
  [] (mount/stop))

(defn restart
  "Stop, reload code, and restart the server. If there is a compile error, use:

  ```
  (tools-ns/refresh)
  ```

  to recompile, and then use `start` once things are good."
  []
  (stop)
  (tools-ns/refresh :after 'user/start))


