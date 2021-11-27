(ns app.model.mm2clj
  "Rewrite the parse tree as Clojure, a simple task except for precedence in binary operators.
   rewrite* is a toplevel function"
  (:require
   [app.model.util :as util]
   [app.model.mmp  :as mmp]
   [app.model.builtins :as bi]
   [clojure.pprint :refer (cl-format)]
   [clojure.set    :as sets]
   [clojure.spec.alpha :as s]
   [taoensso.timbre :as log]))

(def ^:dynamic *debugging?* false)
(def diag (atom {}))
(def tags (atom []))
(def locals (atom [{}]))
(declare map-simplify remove-nils rewrite )
(declare rewrite-bvec-to-sexp reduce-bin-ops flatten-bvec precedence op-precedence)

;;; ToDo:
;;;   - Investigate Small Clojure Interpreter.
;;;   - Look into why you can't do (defrewriter \. ...) That is, use something other than a keyword for the tag.
;;;   - All this stuff belongs in a library!

;;; Similar to ptag/defparse except that it serves no role except to make debugging nicer.
;;; You could eliminate this by global replace of "defrewrite" --> "defmethod rewrite" and removing defn rewrite.
(defmacro defrewrite [tag [obj & keys-form] & body] 
  `(defmethod rewrite-meth ~tag [~'tag ~obj ~@(or keys-form '(& _))]
     (when *debugging?* (cl-format *out* "~A==> ~A~%" (util/nspaces (count @tags)) ~tag))
     (swap! tags #(conj % ~tag))
     (swap! locals #(into [{}] %))
     (let [result# (try ~@body
                        (catch Exception e# (ex-message (.getMessage e#)) {:obj ~obj :rewrite-error? true}))]
     (swap! tags #(-> % rest vec))
     (swap! locals #(-> % rest vec))
     (do (when *debugging?* (cl-format *out* "~A<-- ~A returns ~S~%" (util/nspaces (count @tags)) ~tag result#))
         result#))))

(defn type? [obj type]
  (cond (keyword? type) (= (:_type obj) type)
        (set? type) (type obj)
        (map? type) (type obj)))

(defn map-simplify
  "Recursively traverse the map structures changing records to maps, 
   removing nil map values, and adding :_type value named after the record."
  [m]
  (cond (#{app.model.mmp.JaField app.model.mmp.JaId} (type m)) m ; These are preserved for use during execution. 
        (record? m)
        (-> {:_type (-> m .getClass .getSimpleName keyword)}
            (into (zipmap (keys m) (map map-simplify (vals m))))
            remove-nils),
        (coll? m) (mapv map-simplify m),
        :else m))
        
(defn remove-nils
  "Remove map values that are nil."
  [m]
  (reduce-kv (fn [m k v] (if (= nil v) m (assoc m k v))) {} m))

(defn rewrite-dispatch [tag _ & _] tag)

(defmulti rewrite-meth #'rewrite-dispatch)

(defmethod rewrite-meth \. [& args] ; POD investigate. 
  (log/info "args= " args))

(defn rewrite [obj & keys]
  (cond (map? obj)                  (rewrite-meth (:_type obj) obj keys)
        (seq? obj)                  (map  rewrite obj)
        (vector? obj)               (mapv rewrite obj)
        (string? obj)               obj
        (number? obj)               obj
        (symbol? obj)               obj
        (nil? obj)                  obj                          ; for optional things like (-> m :where rewrite)
        (mmp/binary-operator?  obj) (mmp/binary-operator?  obj)  ; Certain keywords corespond to operators.
        (= java.util.regex.Pattern (type obj)) obj
        :else
        (throw (ex-info (str "Don't know how to rewrite obj: " obj) {:obj obj}))))

;;;----------------------- Evaluation ---------------------------------------
(defn make-map-fn [m]
  `(fn []
     (let [~@(reduce (fn [res vdecl] (into res (rewrite vdecl))) [] (:bound-vars m))]
       ~(-> m :body rewrite))))

;;; POD It would be nice to say *what symbol* is unresolved. In tracking this down,
;;; of course, I will have to watch for cycles.
;;; (user-eval '(+ x y))
(defn user-eval
  "Do clojure eval in namespace app.model.mm-user.
   If the sexp has unresolvable symbols, catch them and return :unresolved-symbol."
  [form & {:keys [verbose?]}]
  (when verbose? (println "eval form: " form))
  (binding [*ns* (find-ns 'app.model.mm-user)]
    (eval form)))

;;;------------------------ Toplevel of rewriting ----------------------------
(defrewrite :JaMapSpec [m]
  (as-> m ?m
      (update-in ?m [:result :preamble :metadata-map] rewrite)
      (assoc  ?m :toplevel (make-map-fn ?m))
      (dissoc ?m :max-calls :line :col :stack :tokens :local :tkn :call-count :bound-vars :result :_type :body)
      (assoc  ?m :map-fn (user-eval (:toplevel ?m)))))

;;; This puts metadata on the function form for use by $map, $filter, $reduce, etc.
;;; User functions also translate using this, but don't use the metadata. 
(defrewrite :JaAtaFn [m]
  (let [vars (mapv #(-> % :name symbol) (:vars m))
        body (-> m :body rewrite)]
    `(-> (fn ~(mapv rewrite (:vars m)) ~body)
         (with-meta {:params '~vars :body '~body}))))

(defrewrite :JaVarDecl [m]
  (let [val (-> m :init-val rewrite)]
    (vector (-> m :var-id :name symbol)
            (if (= :JaAtaFn (:_type val)) (:form val) val))))
            
(defrewrite :JaJsMap
  [m]
  `(-> {}
       ~@(map rewrite (:map-pairs m))))

(defrewrite :JaMapPair
  [m]
  `(assoc ~(:key m) ~(rewrite (:val m)))) ; POD maybe don't want keys to be keywords!

(defrewrite :JaField [m] `(~'bi/access ~(:field-name m)))
(defrewrite :JaId    [m] (-> m :id-name symbol)) ; POD Temporary? 
#_(defrewrite :JaId [m]
  (if (or (:bound? m) (= \$ (get (:name m) 0))) ; POD drop the :bound? part???
    (-> m :name symbol)
    (throw (ex-info "Expected an ID that started with a $." {:arg m}))))

(defrewrite :JaBinOpExp [m]
  (-> m reduce-bin-ops flatten-bvec rewrite))

(defrewrite :JaFilterExp [m]
  `(~'bi/filter-aref
    ~(-> m :operand rewrite)
    ~(-> m :exp-or-index rewrite)))

(defrewrite :BVEC [m]
  (-> m :bvec rewrite-bvec-to-sexp rewrite))

(defrewrite :JaPrimaryFn [m] ; POD might be used later.
  `(~'bi/primary-fn ~(-> m :exp rewrite)))

(defrewrite :JaFnCall [m]
  (let [fname (-> m :fn-name :id-name)
        args (rewrite (:args m))]
    (if (mmp/builtin-fns fname)
      `(~(symbol "bi" fname) ~@args)
      `(~(symbol fname) ~@args))))

(defrewrite :JaArrayAccess [m]
  (mapv rewrite (:exprs m)))

(defrewrite :or  [m] (mmp/binary-operator? m))
(defrewrite :and [m] (mmp/binary-operator? m))

(defrewrite :JaRangeExp [m]
  `(range ~(rewrite (:start m)) (inc ~(rewrite (:stop m)))))

;;;---------------------------- Precedence ordering ---------------------------------------------------------------
;;; A lower :val means tighter binding. For example 1+2*3 means 1+(2*3) because * (300) binds tighter than + (400).
;;; Precedence ordering is done *within* rewriting, thus it is done with mmp symbols, not the bi ones. 
(def op-precedence-tbl ; lower :val means binds tighter. 
  {:<->-op      {:assoc :left :val 1200}
   :->-op       {:assoc :left :val 1100}
   :<--op       {:assoc :left :val 1100}
   :or          {:assoc :left :val 1000}
   :and         {:assoc :left :val 900}
   \<           {:assoc :none :val 800}
   \>           {:assoc :none :val 800}
   :<=          {:assoc :none :val 800}
   :>=          {:assoc :none :val 800}
   :==          {:assoc :none :val 800}
   \=           {:assoc :none :val 800}
   :not=        {:assoc :none :val 800}
   :in          {:assoc :none :val 700}
   \&           {:assoc :left :val 400} ; POD guessing
   \+           {:assoc :left :val 400}
   \-           {:assoc :left :val 400}
   :range       {:assoc :left :val 400} ; POD guessing
   \*           {:assoc :left :val 300}
   :div         {:assoc :left :val 300}
   :mod         {:assoc :left :val 300}
   \/           {:assoc :left :val 300}
   \.           {:assoc :left :val 150} ; Means "left operand is a function; the operator is "apply". Guessing.
   :<ident>     {:assoc :left :val 100}})

(defn precedence [op]
  (if (contains? op-precedence-tbl op)
    (-> op op-precedence-tbl :val)
    100))

(defn reduce-bin-ops
  "Rewrite JaBinOpExp as a map containing :bvec, a vector of the arguments and operators (still nested)."
  [exp]
  (cond (vector? exp) (mapv reduce-bin-ops exp)
        (seq? exp)    (map  reduce-bin-ops exp)
        (and (map? exp) (type? exp :JaBinOpExp))
        (as-> exp ?e
          (assoc ?e :bvec [(-> ?e :exp1 reduce-bin-ops) (:bin-op ?e) (-> ?e :exp2 reduce-bin-ops)])
          (assoc ?e :_type :BVEC)
          (dissoc ?e :exp1 :bin-op :exp2))
        (map? exp) (reduce-kv (fn [m k v] (assoc m k (reduce-bin-ops v))) {} exp)
        :else exp))

;;;**** Walk the structure. When you encounter a BVEC...
;;;      (1) Reduce its :bvec by conj-ing non-BVEC elements and into-ing the :bvec of BVEC elements.
;;;      (2) Call the top-level on the resulting :bvec vector.
(defn flatten-bvec
  "Walk the expression and replace BVECS that are directly nested in BVECS."
  [exp]
  (cond (seq? exp) (map flatten-bvec exp)
        (vector? exp) (mapv flatten-bvec exp)
        (and (map? exp) (type? exp :BVEC))
        (assoc exp :bvec (->> (reduce (fn [r x] (if (type? x :BVEC) (into r (:bvec x)) (conj r x))) [] (:bvec exp))
                              (mapv flatten-bvec)))
        (map? exp) (reduce-kv (fn [m k v] (assoc m k (flatten-bvec v))) {} exp)
        :else exp))
  
(def spec-ops (-> mmp/binary-operator? vals set))

(s/check-asserts true)
(s/def ::op spec-ops)
(s/def ::pos  (s/and integer? pos?)) ; I *think* pos?
(s/def ::prec (s/and integer? pos?))
(s/def ::info-op  (s/keys :req-un [::pos ::op ::prec]))
(s/def ::operators (s/coll-of ::info-op :kind vector?))
(s/def ::info (s/keys :req-un [::args ::operators]))

(defn bvec2info
  "Using the bin-op-vec (at any level of processing), create a map containing information about it."
  [bvec]
  (reduce
   (fn [res [k v]]
     (if (odd? k)
       (-> res
           (update :operators #(conj % {:pos k
                                        :op (rewrite v)
                                        :prec (:val (op-precedence-tbl v))}))
           (update :args #(conj % :$op$)))
       (update res :args #(conj % v))))
   {:operators [] :args []}
   (map #(vector %1 %2) (range (count bvec)) bvec)))

(defn update-op-pos 
  "Update the :pos values in operators according to new shortened :operands."
  [info]
  (let [args (:args info)
        replace-pos (reduce (fn [positions [idx v]]
                              (if (= v :$op$)
                                (conj positions idx)
                                positions))
                            []
                            (map #(vector %1 %2) (-> args count range) args))]
    (assoc info
           :operators
           (loop [operators (:operators info)
                  result []
                  positions replace-pos]
             (let [operator (first operators)
                   is-op? (contains? operator :op)]
               (if (empty? operators)
                 result
                 (recur
                  (rest operators)
                  (if is-op?
                    (conj result (assoc operator :pos (first positions)))
                    (conj result nil)) ; placeholder needed by calling function.
                  (if is-op? (rest positions) positions))))))))

(defn update-args
  "Remove used operands and replace with sexps." 
  [info mod-pos]
  (update info
            :args
            (fn [args]
              (reduce (fn [o pos]
                        (cond (or (= mod-pos (dec pos)) (= mod-pos (inc pos)))  ;; eliminated
                              o,
                              (= mod-pos pos)
                              (conj o (some #(when (= (:pos %) pos) (:form %))  ;; composed sexp
                                            (:operators info))),
                              :else
                              (conj o (nth args pos))))                         ;; no change
                      []
                      (range (count args))))))

(defn rewrite-bvec-to-sexp
  "Process the :bvec of BVEC to a sexps conforming to
    (1) precedence rules (which are only a concern in languages that have C-language-like syntax).
    (2) lisp-like operator before operand ordering (which is a concern for all).
  The result can have embedded un-rewritten stuff in it. Will hit that with be rewritten later."
  [bvec]
  (let [info (bvec2info bvec)]
    (s/assert ::info info)
    (as-> info ?info
      (reduce (fn [info pval]
                (loop [index (-> info :operators count range) 
                       info info]
                  (let [ops (:operators info)]
                    (if (empty? index)
                      info
                      (let [ix (first index) ; Picks out an operator (might not be modified; see pval). 
                            omap (nth ops ix)
                            pos  (:pos omap)
                            prec (:prec omap)
                            omap (as-> omap ?omap
                                   (if (= pval prec)
                                     {:pos pos
                                      :form (list (-> ?omap :op symbol)
                                                  (nth (:args info) (dec pos))
                                                  (nth (:args info) (inc pos)))}
                                     ?omap))]
                        (recur (rest index)
                               (-> info
                                   (assoc :operators (into (conj (subvec ops 0 ix) omap)
                                                           (subvec ops (inc ix))))
                                   (cond-> (= pval prec) (update-args pos)
                                           (= pval prec) update-op-pos))))))))
              ?info
              (-> (map :prec (:operators ?info)) distinct sort))
      (-> ?info :args first))))

(defn rewrite*
  "parse-string, simplify, rewrite and execute, but with controls for partial evaluation, debugging etc.
   With no opts it rewrites without debug output."
  [tag str & {:keys [simplify? rewrite? execute? file? debug? debug-parse?] :as opts}]
  (let [all? (empty? (sets/intersection #{:simplify? :rewrite? :execute} (-> opts keys set)))]
    (binding [*debugging?* debug?
              mmp/*debugging?* debug-parse?]
      (let [result (-> (mmp/parse-string tag (if file? (slurp str) str))
                       :result
                       (cond->
                           (or all? rewrite? simplify?) map-simplify
                           (or all? rewrite?)           rewrite))]
        (cond execute? ((:map-fn result))
              rewrite? (if (= tag :ptag/MapSpec) (:toplevel result) result)
              :else result)))))
