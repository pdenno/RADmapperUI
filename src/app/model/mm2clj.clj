(ns app.model.mm2clj
  "Rewrite the parse tree as clojure. rewrite* is a toplevel function"
  (:require
   [app.model.util :as util]
   [app.model.mmp  :as mmp]
   [app.model.old  :as old]
   [app.model.builtins :as bi]
   [clojure.pprint :refer (cl-format)]
   [clojure.spec.alpha :as s]
   [taoensso.timbre :as log]))

(def debugging? (atom false))
(def diag (atom {}))
(def tags (atom []))
(def locals (atom [{}]))

(declare rewrite*)

;;; ToDo:
;;;   - Investigate Small Clojure Interpreter.
;;;   - Look into why you can't do (defrewriter \. ...) That is, use something other than a keyword for the tag.
;;;   - All this stuff belongs in a library!

;;; Similar to mmp/defparse except that it serves no role except to make debugging nicer.
;;; You could eliminate this by global replace of "defrewrite" --> "defmethod rewrite" and removing defn rewrite.
(defmacro defrewrite [tag [obj & keys-form] & body] 
  `(defmethod rewrite-meth ~tag [~'tag ~obj ~@(or keys-form '(& _))]
     (when @debugging? (cl-format *out* "~A==> ~A~%" (util/nspaces (count @tags)) ~tag))
     (swap! tags #(conj % ~tag))
     (swap! locals #(into [{}] %))
     (let [result# (try ~@body
                        (catch Exception e# {:error (.getMessage e#)
                                             :rewrite-error? true}))]
     (swap! tags #(-> % rest vec))
     (swap! locals #(-> % rest vec))
     (do (when @debugging? (cl-format *out* "~A<-- ~A returns ~S~%" (util/nspaces (count @tags)) ~tag result#))
         result#))))

(declare map-simplify remove-nils rewrite precedence op-precedence)
(declare order-bin-ops reduce-bin-ops)

(defn map-simplify
  "Recursively traverse the map structures changing records to maps, 
   removing nil map values, and adding :_type_ value named after the record."
  [m]
  (cond (record? m)
        (-> {:_type_ (-> m .getClass .getSimpleName keyword)}
            (into (zipmap (keys m) (map map-simplify (vals m))))
            remove-nils),
        (coll? m) (mapv map-simplify m),
        :else m))
        
(defn remove-nils
  "Remove map values that are nil."
  [m]
  (reduce-kv (fn [m k v]
               (if (= nil v)
                 m
                 (assoc m k v)))
             {}
             m))

(defn rewrite-dispatch [tag _ & _] tag)

(defmulti rewrite-meth #'rewrite-dispatch)

(defmethod rewrite-meth \. [& args]
  (log/info "args= " args))

(defrewrite \. [m]
  (log/info "This too: args= " m))
  

(def mmp-constants #{:int :float :string})

(declare rewrite-bi-access)
(def mmp2bi-binops ; These are straight binop translations (to builtin fns and macros).
  {:<= '<=, \< '<, :not= 'not=, :subset 'bi/subset, :++-op 'bi/++, :mod 'bi/mod,
   :<--op 'bi/<-, \* '*, \> '>, :->-op 'bi/->, :>= '>=, :range-op 'bi/range,
   \- '-, :div 'bi/div, :or :or, :== '=, \/ '/, :intersect 'bi/intersect :union 'bi/union, 
   :<->-op 'bi/<->, :and :and, \= 'bi/assign, \+ '+, :superset 'bi/superset,  
   :symdiff 'bi/symdiff, :in 'bi/in, :diff 'bi/diff, :range 'range \& 'bi/strcat,
   :primary-fn 'bi/primary-fn,
   :true true
   ;; These use macro-like
   \. 'bi/access #_rewrite-bi-access})

#_(defn macro-like
  "Argument is a seq. Mostly we we just map rewrite it (op and operands),
   but in a few cases we want to do macro-like things on the arguements."
  [[f & args]]
  (let [trans (mmp2bi-binops f)]
    (if (fn? trans)
      (apply trans args) ; THIS is macro-like.
      `(~trans ~@(map rewrite args)))))

#_(defn rewrite-bi-access
  [[_ obj field-acc]]
  (assert (= :MmFieldAccess (:type field-acc))) ; I don't think it can be an expression evaluating to a :MmFieldAccess 
  (log/info "r-b-a" obj field-acc)
  `(bi/access ~(rewrite obj) ~(:name field-acc)))

(def already-rewritten-ops (-> mmp2bi-binops vals set))
(defn huh? [obj]
  (log/info "Already rewritten:" obj)
  obj)

(defn rewrite [obj & keys]
  (cond (map? obj)                  (rewrite-meth (:_type_ obj) obj keys)
        (vector? obj)               (mapv rewrite obj)
        #_#_(seq? obj)                  (macro-like obj) ; NOPE This does 'macro-like' things. 
        (string? obj)               obj
        (number? obj)               obj
        (symbol? obj)               obj
        ;(= :true obj)               true
        (nil? obj)                  obj              ; for optional things like (-> m :where rewrite)
        (already-rewritten-ops obj) (huh? obj)              ; already rewritten (POD worth tracking down?)
        (mmp2bi-binops obj)        (mmp2bi-binops obj) ; Certain keywords corespond to operators.
        (mmp-constants obj)        obj               ; Certain keywords are constants.
        #_#_(seq? obj)                  obj              ; already rewritten (POD worth tracking down?)
        (= java.util.regex.Pattern (type obj)) obj
        :else
        (throw (ex-info (str "Don't know how to rewrite obj: " obj) {:obj obj}))))

;;;----------------------- Rewriting ---------------------------------------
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

;;; Toplevel of rewriting
(defrewrite :MmMapSpec [m]
  (as-> m ?m
      (update-in ?m [:result :preamble :metadata-map] rewrite)
      (assoc  ?m :toplevel (make-map-fn ?m))
      (dissoc ?m :max-calls :line :col :stack :tokens :local :tkn :call-count :bound-vars :result :_type_ :body)
      (assoc  ?m :map-fn (user-eval (:toplevel ?m)))))

;;; This puts metadata on the function form for use by $map, $filter, $reduce, etc.
;;; User functions also translate using this, but don't use the metadata. 
(defrewrite :MmAtaFn [m]
  (let [vars (mapv #(-> % :name symbol) (:vars m))
        body (-> m :body rewrite)]
    `(-> (fn ~(mapv rewrite (:vars m)) ~body)
         (with-meta {:params '~vars :body '~body}))))

(defrewrite :MmVarDecl [m]
  (let [val (-> m :init-val rewrite)]
    (vector (-> m :var-id :name symbol)
            (if (= :MmAtaFn (:_type_ val)) (:form val) val))))
            
(defrewrite :MmJsMap
  [m]
  `(-> {}
       ~@(map rewrite (:map-pairs m))))

(defrewrite :MmMapPair
  [m]
  `(assoc ~(:key m) ~(rewrite (:val m)))) ; POD maybe don't want keys to be keywords!

(defn bi-access-rewrite
  "Walk the expression rewriting bi/access forms.
   The second argument to a bi/access must be a map with :_type_ :MmFieldAccess."
  [arg]
  (letfn [(rewrite-bi [x]
            (cond (seq? x) (map rewrite-bi x)
                  (= (:_type_ x) :MmFieldAccess) (:name x)
                  :else x))]
    (rewrite-bi arg)))

(defrewrite 'bi/access [m]
  (log/info "bi/access"))

(defrewrite :MmFieldAccess [m] (:name m))

;;; POD bi-access-rewrite (rather than rewrite 2021-11-20). 
(defrewrite :MmExp [m]
  (cond (not (:tail m)) (-> m :atom rewrite),
        (= :MmExpBinopTail (-> m :tail :_type_)) (-> m reduce-bin-ops :bin-ops order-bin-ops bi-access-rewrite #_rewrite),
        :else (throw (ex-info "Some other tail" {:tail (:tail m)}))))

(defrewrite :MmExpBinopTail [m]
  {:op    (-> m :bin-op rewrite)
   :rhs   (-> m :expr   rewrite)})

(defrewrite :MmExpAtom [m]
  (if (contains? m :tail)
    `(~'bi/aref ~(-> m :head rewrite) ; POD needs work
                       ~@(-> m :tail rewrite))
    (-> m :head rewrite)))

(defrewrite :MmPrimaryFn [m]
  `(bi/primary-fn ~(-> m :exp rewrite)))

(defrewrite :MmId [m]
  (if (or (:bound? m) (= \$ (get (:name m) 0))) ; POD drop the :bound? part???
    (-> m :name symbol)
    (throw (ex-info "Expected an ID that started with a $." {:arg m}))))

#_(defrewrite :MmFieldAccess [m]
  (log/info "NOT THIS!")
  (:name m))

(defrewrite :MmFnCall [m]
  (let [fname (:fn-name m)
        args (rewrite (:args m))]
    (if (mmp/mm-builtin-fns fname)
      `(~(symbol "bi" fname) ~@args)
      `(~(symbol fname) ~@args))))

(defrewrite :MmArrayAccess [m]
  (mapv rewrite (:exprs m)))

(defrewrite :or [m]
  (log/info "m = " m))

(defrewrite :MmRangeExp [m]
  `(range ~(rewrite (:start m)) (inc ~(rewrite (:stop m)))))

;;; POD This isn't working! <=================== Investigate later. (Not important.)
#_(defrewrite :true [m]
  true)

;;;============================== Precedence ordering ===================================================
;;;============================== form-bin-ops* = (-> reduce-bin-ops order-bin-ops) =====================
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
   :primary-fn  {:assoc :left :val 850} ; Means "left operand is a function; the operator is "apply". Guessing.
   :<ident>     {:assoc :left :val 100}})

(defn precedence [op]
  (if (contains? op-precedence-tbl op)
    (-> op op-precedence-tbl :val)
    100))

(defn rewrite*
  "mzn/parse-string, simplify, and rewrite, but with controls for partial evaluation, debugging etc.
   With no keys it does all steps without debug output."
  [tag str & {:keys [simplify? rewrite? execute? file? debug? debug-parse? old?] :as opts}]
  (let [all? (not (or (contains? opts :simplify?)
                      (contains? opts :rewrite?)
                      (contains? opts :none?)))
        mmp-db? @mmp/debugging?
        db?           @debugging?]
    (reset! mmp/debugging? debug-parse?)
    (reset!      debugging? debug?)
    (let [result (-> (if old?
                       (old/parse-string tag (if file? (slurp str) str))
                       (mmp/parse-string tag (if file? (slurp str) str)))
                     :result
                     (cond->
                         (or all? rewrite? simplify?) map-simplify
                         (or all? rewrite?)           rewrite))] 
      (reset! mmp/debugging? mmp-db?)
      (reset!     debugging?     db?)
      (cond execute? ((:map-fn result))
            rewrite? (if (= tag :mmp/MapSpec) (:toplevel result) result)
            :else result))))

;;; In the case of $a + $b   the Expr      has :tail {:_type_ :MmExpBinopTail, :bin-op \+,...
;;; In the case of $a[i]     the Expr      has :tail {:_type_ :MmArrayAccess ...
;;; In the case of $a.(b*c)  is a function call. No tail (except for the arg, of course).
(defn reduce-bin-ops
  "Replace nested binary operations/operands with a flat vector (bvec) [operand, op, operand...] in :bin-ops"
  [exp]
  (cond (and (= (:_type_ exp) :MmExp) (:tail exp)) ; a + b
        (let [tail    (-> exp :tail :expr reduce-bin-ops :bin-ops)
              bin-ops (-> (or (:bin-ops exp) []) ; Reduce the head and op... 
                          (conj (-> exp :atom rewrite reduce-bin-ops)) 
                          (conj (-> exp :tail :bin-op))
                          (into tail))]
          (as-> exp ?e
            (assoc  ?e :bin-ops bin-ops)
            (dissoc ?e :atom) ; eliminate the parts reduced (atom and tail). 
            (dissoc ?e :tail))),
        (= (:_type_ exp) :MmExp) ; no tail (Array access and others). 
        (-> exp
            (cond-> (not (:bin-ops exp)) (assoc :bin-ops []))
            (update :bin-ops #(conj % (-> exp :atom rewrite reduce-bin-ops)))
            (dissoc :atom)),
        (map? exp) ; this is the 'preserve' condition
        (reduce-kv 
         (fn [e k v] (assoc e k (reduce-bin-ops v)))
         {}
         exp),
        :else
        exp)) ; this is the 'recursion cutoff' condition

(def spec-ops (-> mmp2bi-binops vals set))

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

(defn order-bin-ops
  "Process a :bin-ops vector into sexps conforming to
  (1) precedence rules (which are only a concern in languages that have C-language-like syntax).
  (2) lisp-like operator before operand ordering (which is a concern for all)."
  [bvec]
  (let [bvec (mapv #(if (:bin-ops %) (-> % :bin-ops order-bin-ops) %) bvec) ; Recursively process primaries to args.
        info (bvec2info bvec)]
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

;;; POD TODO: Remove excessive and, or, + 
#_(defn form-bin-ops* 
  "Convenience function for testing reduce-bin-ops and order-bin-ops."
  [str & {:keys [reduce? file?] :as opts}]
  (let [all? (not (or (contains? opts :rewrite?)
                      (contains? opts :reduce?)))
        mmp-struct (rewrite* ::mmp/expr (if file? (slurp str) str) :simplify? true)]
    (cond-> mmp-struct
      (or all? reduce?) reduce-bin-ops
      all? :bin-ops
      all? order-bin-ops)))
