(ns app.ui.codemirror-impl
  (:require [cljs.spec.alpha :as s]
            [cljsjs.codemirror]
            [com.fulcrologic.fulcro.components :as comp :refer [defsc]]
            [com.fulcrologic.fulcro.dom :as dom]
            [com.wsscode.pathom.connect :as pc]
            [goog.object :as gobj]
            [taoensso.timbre :as log]
            ["codemirror/mode/javascript/javascript"]
            ["codemirror/mode/xml/xml"]
            ["codemirror/addon/edit/matchbrackets"]
            ["codemirror/addon/edit/closebrackets"]
            ["codemirror/addon/fold/foldcode"]
            ["codemirror/addon/fold/foldgutter"]
            ["codemirror/addon/fold/brace-fold"]
            ["codemirror/addon/fold/indent-fold"]
            ["codemirror/addon/selection/active-line"]
            ["codemirror/addon/search/match-highlighter"]
            ["codemirror/addon/search/search"]
            ["codemirror/addon/search/searchcursor"]
            ["codemirror/addon/hint/anyword-hint"]
            ["codemirror/addon/hint/show-hint"]
            ["codemirror/addon/display/placeholder"]
            #_["parinfer-codemirror" :as parinfer-cm]))

;;; Based on Wilker Lucio's https://github.com/wilkerlucio/oge/blob/master/src/com/wsscode/oge/ui/codemirror.cljs

(s/def ::mode (s/or :string string? :obj map?))
(s/def ::theme string?)
(s/def ::indentUnit pos-int?)
(s/def ::smartIndent boolean?)
(s/def ::lineNumbers boolean?)
(s/def ::readOnly boolean?)
(s/def ::value string?)
(s/def ::onChange (s/fspec :args (s/cat :code string?)))
(s/def :editor/options (s/keys :opt [::mode ::theme ::indentUnit ::smartIndent ::lineNumbers]))
(s/def ::props (s/keys :req-un [:file/text] :opt [:editor/options]))
(s/def ::extraKeys (s/map-of string? (s/or :str string? :fn fn?)))

(defn prop-call [comp name & args]
  (when-let [f (-> comp comp/props name)]
    (apply f args)))

(defn html-props [props]
  (->> props
       (remove (fn [[k _]] (namespace k)))
       (into {})
       (clj->js)))

(def oge-cache (atom {}))

(declare autocomplete)

(def data-editor-options {:lineNumbers               true
                          :mode                      "xml"
                          :matchBrackets             true
                          :highlightSelectionMatches true
                          :foldGutter                true
                          :gutters                   ["CodeMirror-linenumbers" "CodeMirror-foldgutter"]})

(def mil-editor-options (merge data-editor-options {:mode "javascript" :theme "material"}))

;;; https://github.com/JedWatson/react-codemirror
(defsc Editor [this {:file/keys [text] :as props}]
  {:query [:file/id :file/text :editor/options]
   :ident :file/id
   :initial-state
   (fn [p] {:file/text ""
            :file/id (:file/id p)
            :editor/options (cond 
                              (= :map-spec (:file/id p)) mil-editor-options
                              (#{:source-data :target-data} (:file/id p)) data-editor-options
                              :else {})})
   :componentDidUpdate ; https://gist.github.com/jaredly/3d227a0275a66dcfb1f3
   (fn [this prev-props _]
     (log/info "This is a componentDidUpdate")
     (let [codemirror (gobj/get this "codemirror")]
       (when-not (= prev-props (comp/props this))
         (.setValue  codemirror (-> this comp/props :file/text))
         (.setCursor codemirror 1 1))))
   :componentDidMount
   (fn [this]
     (let [textarea   (gobj/get this "textNode")
           options    (-> this comp/props :editor/options clj->js)
           process    (-> this comp/props ::process)
           codemirror (js/CodeMirror.fromTextArea textarea options)] ; this creates one.
       (try
         (.on codemirror
              "change"
              #(when (not= (gobj/get % "origin") "setValue")
                 (log/info "change props =" (-> this comp/props))
                 (js/clearTimeout (gobj/get this "editorHold"))
                 (gobj/set this "editorHold" (js/setTimeout (fn [] (gobj/set this "editorHold" false)) 800))
                 #_(log/info "changing...:" (.getValue %))
                 (prop-call this :onChange (.getValue %)))) ; <--- :onChange is a prop
         (.setValue codemirror (-> this comp/props :file/text))
         (when process (process codemirror))
         (catch :default e (log/warn "Error setting up CodeMirror" e)))
       (gobj/set this "codemirror" codemirror)))
   :componentWillUnmount
   (fn [this]
     (when-let [cm (gobj/get this "codemirror")]
       (.toTextArea cm)))}
  ;; render
  (log/info "Editor (data) props=" props)
  (dom/div :.field (js/React.createElement "textarea" #js {:ref #(gobj/set this "textNode" %)
                                                                    :defaultValue text})))

(def ui-editor (comp/factory Editor {:keyfn :editor/id}))

(defn escape-re [input]
  (let [re (js/RegExp. "([.*+?^=!:${}()|[\\]\\/\\\\])" "g")]
    (-> input str (.replace re "\\$1"))))

(defn fuzzy-re [input]
  (-> (reduce (fn [s c] (str s (escape-re c) ".*")) "" input)
      (js/RegExp "i")))

(defn str->keyword [s] (keyword (subs s 1)))

;;; This is just an example. It is written for EQL. 
(defn token-context [{::pc/keys [index-io]} token]
  (let [state      (gobj/get token "state")
        mode       (gobj/get state "mode")
        path-stack (gobj/get state "pathStack")
        find-ctx   (fn find-ctx
                     ([s] (find-ctx s []))
                     ([s ctx]
                      (let [mode (gobj/get s "mode")
                            key  (gobj/get s "key")]
                        (cond
                          ; ident join: [{[:ident x] [|]}]
                          (and (= "join" mode)
                               (= "ident" (gobj/getValueByKeys s #js ["key" "mode"])))
                          (let [key (str->keyword (gobj/getValueByKeys s #js ["key" "key"]))]
                            {:type :attribute :context (conj ctx key)})
                          ; join: [{:child [|]}]
                          (and (= "join" mode) (string? key))
                          (let [key (str->keyword key)]
                            (if (contains? (get index-io #{}) key)
                              {:type :attribute :context (conj ctx key)}
                              (recur (gobj/getValueByKeys s #js ["prev" "prev"]) (conj ctx key))))
                          (not (seq (js->clj s)))
                          {:type :attribute :context ctx}))))]
    (cond
      (and (= "ident" mode)
           (or (nil? (gobj/get path-stack "key"))
               (= (gobj/get token "string") (gobj/get path-stack "key"))))
      {:type :ident}
      (and (= "join" mode)
           (or (= (gobj/get token "string") (gobj/get path-stack "key"))
               (nil? (gobj/get path-stack "key"))))
      (find-ctx (if (= "param-exp" (gobj/getValueByKeys path-stack #js ["prev" "mode"]))
                  (gobj/getValueByKeys path-stack #js ["prev" "prev" "prev"])
                  (gobj/getValueByKeys path-stack #js ["prev" "prev"])))
      (= "attr-list" mode)
      (if (gobj/getValueByKeys path-stack #js ["prev" "mode"])
        (find-ctx (gobj/get path-stack "prev"))
        ; no stack, empty context
        {:type :attribute :context []})
      (= "param-exp" mode)
      (if (and (gobj/getValueByKeys path-stack #js ["prev" "prev" "mode"])
               (or (= "attr-list" (gobj/getValueByKeys path-stack #js ["prev" "mode"]))
                   (gobj/getValueByKeys path-stack #js ["prev" "prev" "prev" "mode"])))
        (find-ctx (gobj/getValueByKeys path-stack #js ["prev" "prev"]))
        ; no stack, empty context
        {:type :attribute :context []}))))

(defn ^:export completions [index token reg]
  (let [ctx (token-context index token)]
    (when reg
      (case (:type ctx)
        :attribute (->> (pc/discover-attrs (assoc index ::pc/cache oge-cache)
                          (->> ctx :context (remove (comp #{">"} namespace)))))
        :ident (into {} (map #(hash-map % {})) (-> index ::pc/idents))
        {}))))

(gobj/set js/window "cljsDeref" deref)

(defn cm-completions [index cm]
  (let [cur   (.getCursor cm)
        ch    (.-ch cur)
        token (.getTokenAt cm cur)
        reg   (subs (.-string token) 0 (- ch (.-start token)))]
    (completions index token reg)))

(defn autocomplete [index cm _]
  (let [cur    (.getCursor cm)
        line   (.-line cur)
        ch     (.-ch cur)
        token  (.getTokenAt cm cur)
        reg    (subs (.-string token) 0 (- ch (.-start token)))
        blank? (#{"[" "{" " " "("} reg)
        start  (if blank? cur (-> js/CodeMirror (.Pos line (- ch (count reg)))))
        end    (if blank? cur (-> js/CodeMirror (.Pos line (gobj/get token "end"))))
        words  (->> (cm-completions index cm) (mapv first))]
    (when words
      (let [fuzzy (if blank? #".*" (fuzzy-re reg))]
        #js {:list (->> words
                        (remove (get index ::pc/autocomplete-ignore #{}))
                        (map str)
                        (filter #(re-find fuzzy %))
                        sort
                        clj->js)
             :from start
             :to   end}))))
