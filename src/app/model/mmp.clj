(ns app.model.mmp
  "Parse the JSONatta-like message mapping language."
  (:require
   [app.model.util :as util]
   [clojure.pprint :refer (cl-format)]
   [clojure.string :as str]
   [clojure.set    :as sets]
   [clojure.spec.alpha :as s]
   [taoensso.timbre :as log]))

;;; The 'defparse' parsing functions pass around complete state. 
;;; The 'parse state' (AKA pstate) is a map with keys:
;;;   :result  - the parse structure from the most recent call to (parse :<some-rule-tag> pstate)
;;;   :tokens  - tokenized content that needs to be parsed into :model. First on this vector is also :tkn.
;;;   :stack   - a stack of tags indicating where in the grammar it is parsing (used for debugging)
;;;   :tkn     - current token, not yet consumed. It is also the first token on :tokens. 
;;;   :line    - line in which token appears.
;;;   :col     - column where token starts. 
;;;   :local   - temporarily stored parse content used later to form a complete grammar element.
;;;              It is a vector (stack) of maps. On entry, defparse pushes a new empty map on it; 
;;;              on exit, it pops it. Macros store and recall push onto the top map of the stack.
;;;              For example use, see :mmp/MapSpec and parse-list-terminated.

;;; ToDo:
;;;   1) All MmId are MmVar (or something like that). 
;;;   2) Simplify MmId. We don't care about bound? ??? Or is there useful checking to be done there?

(def debugging? (atom false))
(def diag (atom nil))
(def small (slurp "./data/map-examples/medium-ata.mmap"))

;;; ============ Tokenizer ===============================================================
;;; POD All this lexer stuff could be integrated with the :builtin stuff of the parser!
(def mm-keywords-basic
  #{"alias" "and" "else" "elseif" "endif" "false" "for" "function" "if" "in" "int" "library" "list" "metadata"
    "of" "or" "return" "source" "string" "target" "then" "transform" "true" "where"})

;;; http://docs.jsonata.org/string-functions
(def mm-string-fns   #{"$string" "$length" "$substring" "$substringBefore" "$substringAfter" "$uppercase"
                       "$lowercase" "$trim" "$pad" "$contains" "$split" "$join" "$match" "$replace"
                       "$eval" "$base64encode" "$base64decode" "$encodeUrlComponent" "$encodeUrl" "$decodeUrlComponent"
                       "$decodeUrl"})
(def mm-numeric-fns  #{"$number" "$abs" "$floor" "$ceil" "$round" "$power" "$sqrt" "$random" "$formatNumber"
                       "$formatBase" "$formatInteger" "$parseInteger"})
(def mm-agg-fns      #{"$sum" "$max" "$min" "$average"})
(def mm-boolean-fns  #{"$boolean" "$not" "$exists"})
(def mm-array-fns    #{"$count" "$append" "$sort" "$reverse" "$shuffle" "$distinct" "$zip"})
(def mm-object-fns   #{"$keys" "$lookup" "$spread" "$merge" "$sift" "$each" "$error" "$assert" "$type"})
(def mm-datetime-fns #{"$now" "$millis" "$fromMillis" "$toMillis"})
(def mm-higher-fns   #{"$map" "$filter" "$single" "$reduce" "$sift"})
(def mm-extended-fns #{"$readFile" "$readSpreadsheet"})

(def mm-builtin-fns (sets/union mm-numeric-fns mm-agg-fns mm-boolean-fns mm-array-fns mm-string-fns
                                mm-object-fns mm-datetime-fns mm-higher-fns mm-extended-fns))
(def mm-keywords (sets/union mm-keywords-basic mm-builtin-fns))

(def mm-builtin-type #{:int :string})

(def ^:private mm-syntactic ; chars that are valid tokens in themselves. 
  #{\[, \], \(, \), \{, \}, \=, \,, \., \:, \;, \*, \+, \/, \-, \<, \>, \%, \&, \\})

(def ^:private mm-long-syntactic ; chars that COULD start a multi-character syntactic elements. 
  #{\<, \>, \=, \., \:, \/}) ; Don't put eol-comment (//) here. \/ is for regex vs divide.

(defrecord MmOp [name])
(defrecord MmId [name bound?])
(defrecord MmFieldAccess [name])
(defrecord MmAtaVar [name])
(defrecord MmEOLcomment [text])

;;; (regex-from-string "/abc\\/.*/ );") 
(defn regex-from-string 
  "Argument starts a JS-like regex. 
   Return a map containing the regex :tkn (java.util.regex.Pattern) and the :raw text"
  [st]
  (assert (str/starts-with? st "/"))
  (let [in-len (count st)
        raw (loop [cnt 1
                   in (subs st 1)
                   done? false
                   out "/"]
              (cond done? out
                    (> cnt in-len) (throw (ex-info "Expected regex terminating /" {:string st}))
                    :else (recur (inc cnt)
                                 (if (str/starts-with? in "\\") (subs in 2) (subs in 1))
                                 (str/starts-with? in "/")
                                 (if (str/starts-with? in "\\") (str out "\\" (subs in 1 2)) (str out (subs in 0 1))))))]
    {:raw raw :tkn (re-pattern (subs raw 1 (-> raw count dec)))}))

;;; {:tkn \/, :line 1, :col 1}
;;; POD This relies on the regex being in-line in a function! (e.g. $match("foovar", /foo/)).
;;;     Should be able to stick with this basic design (looking at token queue) even for things
;;;     like JS let re = /ab+c/;
(defn regex-or-divide
  "Return as :tkn either a Clojure regex or a /.
   Unlike most lexing tasks, this one looks backward for a call
   to any of the functions used with regex."
  [st tkns]
  (let [len (count tkns)]
    (if (some #{"$match" "$contains" "$split" "$replace"}
              (->> (subvec tkns (if (< len 4) 0 (- len 4))) (map :tkn)))
      (regex-from-string st)
      {:raw "/" :tkn \/})))
                   
;;; POD multi-line comment (e.g. /* ... */ would go in here, sort of. 
(defn read-long-syntactic [st ws tkns]
  (let [len (count st)
        c0  (nth st 0)
        c1  (and (> len 1) (nth st 1))]
    (when-let [result (cond (and (= c0 \/) (= c1 \/)) {:raw "//" :tkn :eol-comment}
                            (= c0 \/) (regex-or-divide st tkns)
                            (and (= c0 \<) (= c1 \=)) {:raw "<=" :tkn :<=}
                            (and (= c0 \>) (= c1 \=)) {:raw ">=" :tkn :>=}
                            (and (= c0 \=) (= c1 \=)) {:raw "==" :tkn :==}
                            (and (= c0 \:) (= c1 \=)) {:raw ":=" :tkn :binding}
                            (and (= c0 \.) (= c1 \.)) {:raw ".." :tkn :range}
                            (and (= c0 \!) (= c1 \=)) {:raw "!=" :tkn :!=})]
      (assoc result :ws ws))))

(defn position-break 
  "Return the first position in s containing a syntactic character, ws,
   or nil if it contains none."
  [s]
  (let [len (count s)]
    (loop [n 0]
      (let [c (get s n)]
        (cond
          (= len n) nil
          (mm-long-syntactic c) n ; POD swapped with mm-syntactic
          (mm-syntactic c) n
          (#{\space \tab \newline} c) n
          :else (recur (inc n)))))))

(defn whitesp 
  "Evaluates to whitespace at head of string or empty string if none."
  [s] ; https://stackoverflow.com/questions/15020669/clojure-multiline-regular-expression
  (if s (or (nth (re-matches #"(?s)(\s+).*$" s) 1) "") ""))

;;; https://www.regular-expressions.info/modifiers.html (?s) allows  .* to match all characters including line breaks. 
(defn token-from-string
  "Return a map with keys :ws, :raw and :tkn from the front of the argument string."
  [stream line tkns]
  (let [ws (whitesp stream)
        s (subs stream (count ws))
        c (first s)]
    ;(cl-format *out* "~%ws = ~S~%c = ~S~%STREAM = ~S" ws c stream)
    (or  (and (empty? s) {:ws ws :raw "" :tkn :eof})                    ; EOF
         (when-let [[_ cm] (re-matches #"(?s)(\/\/[^\n]*).*" s)]        ; EOL comment
           {:ws ws :raw cm :tkn (->MmEOLcomment cm)})
         (and (mm-long-syntactic c) (read-long-syntactic s ws tkns))    ; /regex-pattern/ ++, <=, == etc. 
         (and (mm-syntactic c) {:ws ws :raw (str c) :tkn c})            ; literal syntactic char.
         (when-let [[_ num] (re-matches #"(?s)(\d+(\.\d+(e[+-]?\d+)?)?).*" s)]
           {:ws ws :raw num :tkn (read-string num)}),                   ; number
         (when-let [[_ st] (re-matches #"(?s)(\"[^\"]*\").*" s)]        ; string literal
           {:ws ws :raw st :tkn (read-string st)})
         (let [pos (position-break s)
               word (subs s 0 (or pos (count s)))]
           (or
            (and (mm-builtin-fns word) {:ws ws :raw word :tkn word})
            (and (mm-keywords word) {:ws ws :raw word :tkn (keyword word)})
            (when-let [[_ id] (re-matches #"^([\$,a-zA-Z][A-Za-z0-9\_\?]*).*" word)]      ; identifers, two types.
              (if (str/starts-with? id "$")
                {:ws ws :raw id :tkn (->MmId id nil)}
                {:ws ws :raw id :tkn (->MmFieldAccess id)}))))
         (throw (ex-info "Char starts no known token: " {:raw c :line line})))))

(defn tokenize
  "Return a vector of tokens. A token is a map with keys :tkn, :line :col."
  [in-string]
  (loop [s in-string
         tkns []
         line 1
         col 1]
    (let [lex (token-from-string s line tkns) ; Returns a map with keys :ws :raw and :tkn.
          new-lines (count (re-seq #"\n" (:ws lex))) ; :ws is in front of token. 
          col (if (> new-lines 0)
                (- (count (:ws lex)) (str/last-index-of (:ws lex) "\n"))
                (+ (count (:ws lex)) col))]
      (if (= :eof (:tkn lex))
        (conj tkns {:tkn :eof :line line :col col})
        (recur
         (subs s (+ (count (:raw lex)) (count (:ws lex))))
         (conj tkns {:tkn (:tkn lex) :line (+ line new-lines) :col col})
         (+ line new-lines)
         (+ col (count (:raw lex))))))))

;;; (parse-string example)
(def example (slurp "data/map-examples/medium-ata.mmap"))

;;; ============ Parser Utilities ============================================================
(defn look
  "Returns a token, not the pstate."
  [pstate n]
  (if (>= n (count (:tokens pstate)))
    :eof
    (-> (nth (:tokens pstate) n) :tkn)))

(defn match-tkn
  "Return true if token matches test, which is a string, character, fn or regex."
  [test tkn]
  (cond (= test tkn) true
        (set? test) (test tkn)
        (fn? test) (test tkn)
        (instance? java.util.regex.Pattern test) (re-matches test tkn)
        :else false))

(defn eat-token-aux
  "The actual work of eating a token."
  [pstate]
  (let [next-up (-> pstate :tokens second)]
    (-> pstate
        (assoc :tkn  (or (:tkn next-up) :eof))
        (assoc :line (:line next-up))
        (assoc :col  (:col next-up))
        (assoc :tokens (vec (rest (:tokens pstate)))))))

(defn eat-token
  "Move head of :tokens to :tkn ('consuming' the old :tkn) With 2 args, test :tkn first."
  ([pstate] (eat-token-aux pstate))
  ([pstate test]
   (if (match-tkn test (:tkn pstate))
       (eat-token-aux pstate)
       (throw (ex-info "eat-token test failed" {:test test :tkn (:tkn pstate) :pstate pstate})))))

(defn token-vec [pstate] (mapv :tkn (:tokens pstate)))

(def balanced-map "What balances with the opening syntax?" { \{ \}, \( \), \[ \] :2d-array-open :2d-array-close})
(def balanced-inv (sets/map-invert balanced-map))
  
(defn find-token
  "Return position if tkn is found within the item (before semicolon)."
  [tvec tkn & {:keys [stop-tokens stop-pos]}]
  (when (not-empty tvec)
    (let [stop-pos (or stop-pos (->> (map #(.indexOf tvec %) stop-tokens) (apply max)))
          stop-pos (if (pos? stop-pos) stop-pos (count tvec)) ; In testing, might not have full item; not stop. 
          tkn-pos  (.indexOf tvec tkn)]
      (cond (== tkn-pos  -1) nil,
            (and (pos? stop-pos) (< stop-pos tkn-pos)) nil,
            :else tkn-pos))))

;;; (find-balanced-pos [ \{, \{, :foo, \}, \}, ]     \}) ==> 4
(defn find-balanced-pos
  "Return the position of a balanced instance of the argument token (a close-syntax token).
   Thus if tvec is [ \\{, \\{, foo, \\}, \\}, ] it is 4, not 3. Return nil if none."
  [tvec close-tkn]
  (when-let [open-tkn (balanced-inv close-tkn)]
    (assert (= open-tkn (first tvec)))
    (loop [cnt 1
           pos 0
           tvec (rest tvec)]
      (cond (== 0 cnt) pos
            (empty? tvec) nil
            :else
            (let [tkn (first tvec)]
              (recur (cond (= tkn open-tkn)  (inc cnt)
                           (= tkn close-tkn) (dec cnt)
                           :else cnt)
                     (inc pos)
                     (rest tvec)))))))

(defn balanced? 
  "Return true if, before position POS there is a closing syntax character for each 
  argument TKN opening syntax character." 
  [tvec open-tkn pos]
  (let [close-tkn (get balanced-map open-tkn)]
    (== 0 (reduce (fn [cnt tkn]
                    (cond (= tkn open-tkn) (inc cnt)
                          (= tkn close-tkn) (dec cnt)
                          :else cnt))
                  0
                  (subvec tvec 0 pos)))))

(defmacro defparse [tag [pstate & keys-form] & body]
  `(defmethod parse ~tag [~'tag ~pstate ~@(or keys-form '(& _))]
     (when @debugging? (cl-format *out* "~%~A==> ~A" (util/nspaces (* 3 (-> ~pstate :stack count))) ~tag))
     (if (<= (:call-count ~pstate) (:max-calls ~pstate))
       (as-> ~pstate ~pstate
         (update ~pstate :call-count inc)
         (update ~pstate :stack conj ~tag)
         (update ~pstate :local #(into [{:locals-for ~tag}] %))
         ~@body
         (if (not-empty (:stack ~pstate)) (update ~pstate :stack pop) ~pstate)
         (update ~pstate :local #(vec (rest %)))
         (do (when @debugging? (cl-format *out* "~%~A<-- ~A   ~S"
                                          (util/nspaces (* 3 (-> ~pstate :stack count)))
                                          ~tag
                                          (:result ~pstate)))
             ~pstate))
       (throw (ex-info "Exceeded parse call-count (Bug in a defparse?)." {:pstate ~pstate})))))

;;; Abbreviated for simple forms such as builtins. 
(defmacro defparse-auto [tag test]
  (let [pstate# nil]
    `(defparse ~tag
       [pstate#]
       (-> pstate#
           (assoc :result (:tkn pstate#))
           (eat-token pstate# ~test)))))

;;; This is an abstraction to protect :result while something else is swapped in.
;;; The 'from' is what key of ps to take from (defaults to :result). 
(defmacro store [ps key & [from]]
  `(let [ps# ~ps
         key# ~key]
     (assoc-in ps# [:local 0 key#]
               (~(or from :result) ps#))))

;;; ...and this is for getting the value back. 
(defmacro recall [ps tag]
  `(let [ps# ~ps]
     (-> ~ps :local first ~tag)))

(defn parse-dispatch [tag & _] tag)

(defmulti parse #'parse-dispatch)

(defn make-pstate
  "Make a parse state map from tokens, includes separating comments from code."
  [tokens+comments]
  (let [tokens   (remove #(instance? MmEOLcomment (:tkn %)) tokens+comments)
        comments (filter #(instance? MmEOLcomment (:tkn %)) tokens+comments)]
  {:tokens (vec tokens)
   :tkn (-> tokens first :tkn)
   :stack []
   :local []
   :call-count 0
   :max-calls (* (count tokens) 20)
   :comments comments}))

(defn parse-string
  "Toplevel parsing function.
  NB: This function is typically used for debugging with a literal string argument.
  If the text is intended to have JS escape, \\, in it, it has to be escaped!"
  ([str] (parse-string :mmp/MapSpec str))
  ([tag str]
   (let [pstate (->> str tokenize make-pstate (parse tag))]
     (if (not= (:tkn pstate) :eof)
       (do (when @debugging? (cl-format *out* "~2%*** Tokens remain:~%"))
           pstate)
       pstate))))

(defn esc-esc
  "Escape characters in input are intended for the JS-like target language, not Clojure.
   Thus this escapes them. (It duplicates backslash.)
   I don't think this is what re-quote-replacement does!"
  [in-str]
  (loop [input in-str
         output ""]
    (if (empty? input) output
        (recur
         (subs input 1)
         (if (str/starts-with? input "\\")
           (str output "\\")
           (str output (subs input 0 1)))))))

(defn parse-file
  "Parse a whole file given a filename string."
  [filename]
  (parse-string :mmp/MapSpec (-> filename slurp esc-esc)))

(defn parse-ok?
  "Return true if the string parses okay."
  [tag text]
  (as-> (parse-string tag text) ?pstate
    (and (= :eof (-> ?pstate :tokens first :tkn))
         (or (not (contains? (s/registry) tag))
             (s/valid? tag (:result ?pstate))))))

;;;========================= Implementation of Grammar ==========================
(defn parse-list
  "Does parse parametrically for <open-char> [ <item> <char-sep>... ] <close-char>"
  ([pstate char-open char-close char-sep]
   (parse-list pstate char-open char-close char-sep :mmp/exp))
  ([pstate char-open char-close char-sep parse-tag]
   (when @debugging?
     (cl-format *out* "~%>>>>>>>>>>>>>> parse-list (~A) >>>>>>>>>>>>>>>>>>" parse-tag))
   (let [final-ps
         (as-> pstate ?ps
           (eat-token ?ps char-open)
           (assoc-in ?ps [:local 0 :items] [])
           (loop [ps ?ps]
             (cond
               (= :eof (:tkn ps))
               (throw (ex-info "parsing a list" {:tag parse-tag :pstate ps})),
               (= char-close (:tkn ps))
               (as-> ps ?ps1
                 (eat-token ?ps1)
                 (assoc ?ps1 :result (recall ?ps1 :items))),
               :else
               (as-> ps ?ps1
                 (parse parse-tag ?ps1)
                 (update-in ?ps1 [:local 0 :items] conj (:result ?ps1))
                 (recur (cond-> ?ps1 (= char-sep (:tkn ?ps1)) (eat-token char-sep)))))))]
     (when @debugging?
       (println "\nCollected" (:result final-ps))
       (println "\n<<<<<<<<<<<<<<<<<<<<< parse-list <<<<<<<<<<<<<<<<<<<<<<<"))
     final-ps)))

(defn parse-list-terminated
  "Does parse parametrically for '[ <item> ','... ] <terminator>'. Does not eat terminator."
  [pstate & {:keys [term-fn sep-fn parse-tag] :or {sep-fn #(= \; %)
                                                   term-fn #(= \} %)
                                                   parse-tag :mmp/exp}}]
  (when @debugging?
    (cl-format *out* "~%>>>>>>>>>>>>>> parse-list-terminated (~A) >>>>>>>>>>>>>>>>>>" parse-tag))
  (let [final-ps
        (as-> pstate ?ps
          (assoc-in ?ps [:local 0 :items] [])
          (loop [ps ?ps]
            (cond
              (= :eof (:tkn ps))  (throw (ex-info "parsing a terminated list" {:tag parse-tag :pstate ps}))
              (term-fn (:tkn ps)) (assoc ps :result (recall ps :items)),
              :else
              (as-> ps ?ps
                (parse parse-tag ?ps)
                (update-in ?ps [:local 0 :items] conj (:result ?ps))
                (recur (cond-> ?ps (sep-fn (:tkn ?ps)) (eat-token #{\,\;})))))))]
    (when @debugging?
      (println "\nCollected" (:result final-ps))
      (println "\n<<<<<<<<<<<<<<<<< parse-list-terminated <<<<<<<<<<<<<<<<"))
    final-ps))

;;; <builtin-num-bin-op> ::= + | - | * | / | div | mod
(def builtin-num-bin-op #{\+ \- \* \/ \% :div :mod})
(defparse-auto :mmp/builtin-num-bin-op builtin-num-bin-op)

;;; :range is NOT a bin-op!
;;;  <builtin-bin-op> ::= . | & | < | > | <= | >= | == | = | != | and | or
(def builtin-bin-op
  (into #{\. \< \> :<= :>= :== \= :not= \& :and :or}
        builtin-num-bin-op))
(defparse-auto :mmp/builtin-bin-op builtin-bin-op)

;;; <builtin-num-un-op> ::= + | -
(def builtin-num-un-op #{\+, \-})
(defparse-auto :mmp/builtin-num-un-op builtin-num-un-op)

;;; <builtin-un-op> ::= "not" | <builtin-num-un-op>
(def builtin-un-op (conj builtin-num-un-op :not))
(defparse-auto :mmp/builtin-un-op builtin-un-op)

;;; <builtin-op> ::= <builtin-bin-op> | <builtin-un-op>
(def builtin-op
  (sets/union builtin-bin-op
              builtin-un-op))
(defparse-auto :mmp/builtin-op builtin-op)

(defparse-auto :mmp/builtin-fn mm-builtin-fns)

(defn mm-id?      [x] (instance? MmId x))
(defn mm-field-access? [x] (instance? MmFieldAccess x))

;;;======================================================================================
;;;=============================== Message Mapper Grammar ===============================
(s/def ::MapSpec (s/keys :req-un [::body]))
(defrecord MmMapSpec [name preamble bound-vars body])
;;; <transform> ::= ( 'transform' <id> '{' <preamble> '}' )? ( '('  <global-params>* <js-map>* ')' | <js-map>* )
(defparse :mmp/MapSpec ; top-level grammar element. 
  [pstate]
  (let [has-bindings? (atom nil)] ; <exp> wrapped in parentheses could just be a primary. 
    (as-> pstate ?ps
      (if (= :transform (:tkn ?ps))
        (as-> ?ps ?ps1
          (eat-token ?ps1 :transform)
          (parse :mmp/ident ?ps1)
          (store ?ps1 :trans-name)
          (eat-token ?ps1 \{)
          (parse :mmp/preamble ?ps1)
          (store ?ps1 :preamble)
          (eat-token ?ps1 \})
          (eat-token ?ps1 \;))
        ?ps)
      (assoc-in ?ps [:local 0 :bound-vars] [])
      (if (= \( (:tkn ?ps)) ; "let body" or primary
        (let [whole-tvec (token-vec ?ps)]
          (if-let [balance-pos (find-balanced-pos whole-tvec \))]
            (let [tvec (subvec whole-tvec 0 (inc balance-pos))]
               (loop [ps (eat-token ?ps \()
                      tvec tvec]
                      (cond (empty? tvec) ps
                            (not (find-token tvec :binding :stop-pos (min balance-pos (-> tvec count dec)))) ps
                            :else (let [new-ps (as-> ps ?ps2
                                                 (parse :mmp/var-decl ?ps2)
                                                 (update-in ?ps2 [:local 0 :bound-vars] conj (:result ?ps2))
                                                 (assoc ?ps2 :bound-vars (-> ?ps2 :local first :bound-vars))) ; update for immediate use.
                                        new-tvec (subvec tvec (- (count tvec) (-> new-ps :tokens count)))]
                                    (reset! has-bindings? true)
                                    (recur new-ps new-tvec)))))
            (throw (ex-info "Unbalanced open parenthesis" {:pstate ?ps}))))
        ?ps)
      (parse :mmp/exp ?ps)
      (store ?ps :body)
      (if @has-bindings? (eat-token ?ps \)) ?ps)
      (assoc ?ps :result (->MmMapSpec (recall ?ps :trans-name)
                                      (recall ?ps :preamble)
                                      (recall ?ps :bound-vars)
                                      (recall ?ps :body))))))

;;; id-type-pair ::= <ident> ':=' <exp> ';'
(defrecord MmVarDecl [var-id init-val])
(defparse :mmp/var-decl
  [pstate]
  (as-> pstate ?ps
    (parse :mmp/ident ?ps)
    (store ?ps :param-id)
    (if (mm-builtin-fns (recall ?ps :param-id))
      ;; POD Needs work. This won't be seen currently. Instead get an error "expecting an identifer"
      (throw (ex-info (str "Attempting to rebind the built-in fn " (recall ?ps :param-id)) {}))
      ?ps)
    (eat-token ?ps :binding)
    (parse :mmp/exp ?ps)
    (store ?ps :init-val)
    (eat-token ?ps \;)
    (assoc ?ps :result (->MmVarDecl (recall ?ps :param-id)
                                    (recall ?ps :init-val)))))


(def preamble-key? #{:source :target :library :metadata})
(defparse :mmp/preamble
  [pstate]
  (as-> pstate ?ps
    (assoc-in ?ps [:local 0 :preamble-decls] [])
    (loop [ps ?ps]
      (if (not (preamble-key? (:tkn ps)))
        ps
        (recur
         (as-> ps ?ps1
           (cond (= (:tkn ps) :source)
                 (parse :mmp/source ?ps1)
                 (= (:tkn ps) :target)
                 (parse :mmp/target ?ps1)
                 (= (:tkn ps) :library)
                 (parse :mmp/library ?ps1)
                 (= (:tkn ps) :metadata)
                 (parse :mmp/metadata ?ps1))
           (update-in ?ps1 [:local 0 :preamble-decls] conj (:result ?ps1))))))
    (assoc ?ps :result (recall ?ps :preamble-decls))))

(defrecord MmSource [uri source-alias])
(defparse :mmp/source
  [pstate]
  (as-> pstate ?ps
    (eat-token ?ps :source)
    (store ?ps :uri :tkn)
    (eat-token ?ps string?)
    (eat-token ?ps \:)
    (parse :mmp/ident ?ps)
    (eat-token ?ps \;)
    (assoc ?ps :result (->MmSource (recall ?ps :uri) (:result ?ps)))))

(defrecord MmTarget [uri target-alias])
(defparse :mmp/target
  [pstate]
  (as-> pstate ?ps
    (eat-token ?ps :target)
    (store ?ps :uri :tkn)
    (eat-token ?ps string?)
    (eat-token ?ps \:)
    (parse :mmp/ident ?ps)
    (eat-token ?ps \;)
    (assoc ?ps :result (->MmTarget (recall ?ps :uri) (:result ?ps)))))

(defrecord MmLibrary [uri library-alias])
(defparse :mmp/library
  [pstate]
  (as-> pstate ?ps
    (eat-token ?ps :library)
    (store ?ps :uri :tkn)
    (eat-token ?ps string?)
    (eat-token ?ps \:)
    (parse :mmp/ident ?ps)
    (eat-token ?ps \;)
    (assoc ?ps :result (->MmLibrary (recall ?ps :uri) (:result ?ps)))))

(defrecord MmMetadata [metadata-map])
(defparse :mmp/metadata
  [pstate]
  (as-> pstate ?ps
    (eat-token ?ps :metadata)
    (parse-list ?ps \{ \} \, :mmp/map-pair)
    (assoc ?ps :result (->MmMetadata (:result ?ps)))))

(defrecord MmVarType [type-name])
(defparse :mmp/type ; POD Needs work
  [pstate]
  (as-> pstate ?ps
      (assoc ?ps :result (->MmVarType (:tkn ?ps)))
      (eat-token ?ps #(or (mm-builtin-type %) (mm-id? %)))))

;;; This should return a <call-exp> at the end of path.
(defparse :mmp/map-call
  [pstate]
  (parse :mmp/exp pstate)) 

(defparse :mmp/map-comprehension
  [pstate]
  (parse :mmp/list-comprehension pstate))
      
;;;--------------------- exp ----------------------------------------------------------
(defn literal? [tkn]
  (or (string? tkn)
      (number? tkn)
      (#{:true :false} tkn)
      (= java.util.regex.Pattern (type tkn))))

(defrecord MmExp [atom tail])
(defrecord MmExpUnOp [uni-op atom])

(defrecord MmExpAtom [head tail])
;;; <exp> ::= <expr-atom> <expr-binop-tail>
(defparse :mmp/exp
  [ps]
  (as-> ps ?ps
    (parse :mmp/exp-atom ?ps)
    (store ?ps :atom)
    (if (builtin-bin-op (:tkn ?ps))
      (as-> ?ps ?ps1
        (parse :mmp/exp-binop-tail ?ps1)
        (store ?ps1 :tail))
      (assoc-in ?ps [:local 0 :tail] nil))
    (assoc ?ps :result (->MmExp (recall ?ps :atom) (recall ?ps :tail)))))

;;; Example: BPCI.cac_InvoiceLine.(cac_Price.cbc_PriceAmount * cbc_InvoicedQuantity))
#_(defparse :mmp/primary-fn
  [ps]
  (-> MmPrimaryFn (parse :mmp/exp ps)))

;;; <expr-atom> ::= <expr-atom-head> <expr-atom-tail> <annotations>
(defparse :mmp/exp-atom
  [pstate]
  (as-> pstate ?ps
    (parse :mmp/exp-atom-head ?ps)
    (store ?ps :head)
    (parse :mmp/exp-atom-tail ?ps)
    (store ?ps :tail)
    (assoc ?ps :result (->MmExpAtom
                        (recall ?ps :head)
                        (recall ?ps :tail))))) 

;;; exp-atom-head ::= <js-map> | (<builtin-un-on> <exp>) | '[' <exp> ']' | <range-exp> | <if-exp> | <fn-call>
(defparse :mmp/exp-atom-head
  [ps]
  (let [tkn (:tkn ps)
        tvec (token-vec ps)
        close-list-pos (when (= (first tvec) \[) (find-balanced-pos tvec \]))
        range-pos      (when close-list-pos
                         (find-token tvec :range :stop-pos close-list-pos))
        tkn2 (look ps 1)]
    (cond (builtin-un-op tkn)                            ; <builtin-un-op> <exp>
          (as-> ps ?ps
            (eat-token ?ps)
            (parse :mmp/exp ?ps)
            (assoc ?ps :result (->MmExpUnOp tkn (:result ?ps)))),
          (= \( tkn)                                   ; ( <exp> )
          (as-> ps ?ps
            (eat-token ?ps)
            (parse :mmp/exp ?ps)
            (eat-token ?ps \))
            (assoc-in ?ps [:result :primary?] true))
          (= tkn :function) (parse :mmp/ata-fn ps),
          (= tkn :if) (parse :mmp/if-exp ps),                       ; <if-exp>
          (= tkn \{)  (parse :mmp/js-map ps),                       ; <js-map>
          (and (= tkn \[)  close-list-pos range-pos (< range-pos close-list-pos))
          (parse :mmp/range-exp ps),                                ; <range-exp>
          (= tkn \[)  (parse :mmp/list ps)
          (and (or (mm-builtin-fns tkn) (mm-id? tkn)) (= \( tkn2)) ; <fn-call>
          (parse :mmp/fn-call ps) 
          (mm-id? tkn)   (parse :mmp/ident ps),
          (mm-field-access? tkn) (parse :mmp/field-access ps),
          (literal? tkn) (parse :mmp/literal ps), 
          :else
          (throw (ex-info "expected an expression, unary-op, ident, field accces, [, (, or literal" 
                           {:got tkn :pstate ps})))))

(defrecord MmArrayAccess [exprs])
;;;  <expr-atom-tail> ::= ε | <array-access-tail> <expr-atom-tail>
(defparse :mmp/exp-atom-tail
  [pstate]
  (if (= \[ (:tkn pstate))
    (as-> pstate ?ps
      (parse :mmp/array-access-tail ?ps)
      (assoc ?ps :result (->MmArrayAccess (:result ?ps))))
    (assoc pstate :result nil)))

;;; <list-access-tail> :mmp/= "[" <exp> "," ... "]"
(defparse :mmp/array-access-tail
  [pstate]
  (parse-list pstate \[ \] \, :mmp/exp))

(defrecord MmExpBinopTail [bin-op expr])
;(defrecord MmPrimaryFn [exp])
(defparse :mmp/exp-binop-tail
  [ps]
  (let [tkn  (:tkn ps)
        tkn2 (look ps 1)]
    (if (and (= tkn \.) (= tkn2 \()) ; Then PrimaryFn
      (as-> ps ?ps
        (eat-token ?ps \.)
        (parse :mmp/exp ?ps)
        (assoc ?ps :result
               (->MmExpBinopTail
                :primary-fn 
                (:result ?ps))))
      ;; POD I think the grammar is botched here. The [ ] should be BNF optional, not terminals!
      ;; <expr-binop-tail> ::= "[" <bin-op> <exp> "]"
      (as-> ps ?ps
        (parse :mmp/bin-op ?ps)
        (store ?ps :bin-op)
        (parse :mmp/exp ?ps)
        (assoc ?ps :result (->MmExpBinopTail
                            (recall ?ps :bin-op)
                            (:result ?ps)))))))

;;; <bin-op> ::= <builtin-bin-op> (see list of them)
(defparse :mmp/bin-op
  [pstate]
  (let [tkn (:tkn pstate)]
    (if (builtin-bin-op tkn)
      (-> pstate (assoc :result tkn) eat-token)
      (throw (ex-info "expected a binary operator" {:got tkn :pstate pstate})))))

(defrecord MmMapPair [key val])
;;; <map-par> ::=  <string>" ":" <exp> 
(defparse :mmp/map-pair
  [pstate]
  (as-> pstate ?ps
    (parse :mmp/string ?ps)
    (store ?ps :key)
    (eat-token ?ps \:) 
    (parse :mmp/exp ?ps)
    (assoc ?ps :result (->MmMapPair
                        (recall ?ps :key)
                        (:result ?ps)))))

;;; <js-map> ::= "{" <map-pair> [, <map-pair> ]* "}"
;;; (parse-string :mmp/js-map "{\"foo\" : 1, \"bar\": 2}")
(defrecord MmJsMap [map-pairs])
(defparse :mmp/js-map
  [pstate]
  (as-> pstate ?ps
    (parse-list ?ps \{ \} \, :mmp/map-pair)
    (assoc ?ps :result (->MmJsMap (:result ?ps)))))

;;;------------ 'atomic' expressions --------------------------------------
(defn is-bound? [ps tkn]
  (some #(= (:name tkn) %)
        (->> ps :bound-vars (map #(-> % :var-id :name)))))

(defn ata-var?
  [tkn]
  (and (mm-id? tkn)
       (= \$ (get (:name tkn) 0))))

;;; POD I'm not sure I need both ident and ata-var! (I have also field access.)
(defparse :mmp/ident
  [pstate]
  (let [glob? (is-bound? pstate (:tkn pstate))
        tkn (if glob? (assoc (:tkn pstate) :bound? true) (:tkn pstate))]
    (if (mm-id? tkn)
      (-> pstate (assoc :result tkn) eat-token)
      (throw (ex-info "expected an identifier" {:got tkn :pstate pstate})))))

(defparse :mmp/field-access
  [pstate]
  (let [tkn (:tkn pstate)]
  (if (mm-field-access? tkn)
    (-> pstate (assoc :result tkn) eat-token)
    (throw (ex-info "expected an identifier" {:got tkn :pstate pstate})))))

(defparse :mmp/ata-var
  [ps]
  (if (ata-var? (:tkn ps))
    (parse :mmp/ident ps)
    (throw (ex-info "expected JSONata variable (thing starting with $)"
                    {:got (:tkn ps) :pstate ps}))))

;;; The JSONata range expression is a bit weird; it is not a binary op but a construct with [ and ]. 
;;; <range-exp> ::= '[' <exp> '..' <exp> ']'
(defrecord MmRangeExp [start stop])
(defparse :mmp/range-exp
  [ps]
  (as-> ps ?ps
    (eat-token ?ps \[)
    (parse :mmp/exp ?ps)
    (store ?ps :start)
    (eat-token ?ps :range)
    (parse :mmp/exp ?ps)
    (store ?ps :stop)
    (eat-token ?ps \])
    (assoc ?ps :result (->MmRangeExp (recall ?ps :start) (recall ?ps :stop)))))

(defparse :mmp/list
  [pstate]
  (parse-list pstate \[ \] \, :mmp/exp))

(defparse :mmp/string
  [pstate]
  (let [tkn (:tkn pstate)]
    (if (string? tkn)
      (-> pstate (assoc :result tkn) eat-token)
      (throw (ex-info "expected a string literal" {:got tkn :pstate pstate})))))

(defparse :mmp/literal
  [pstate]
  (let [tkn (:tkn pstate)]
    (if (literal? tkn)
      (-> pstate (assoc :result tkn) eat-token)
      (throw (ex-info "expected a literal" {:got tkn :pstate pstate})))))

(defrecord MmElseIf [cond then])
(defrecord MmIfExp [condition then elseif else])
;;; <if-exp> ::= "if" <exp> "then" <exp> ("elseif" <exp> "then" <exp>)* "else" <exp> "endif"
(defparse :mmp/if-exp
  [ps]
  (as-> ps ?ps
    (eat-token ?ps :if)
    (parse :mmp/exp ?ps)
    (store ?ps :condition)
    (eat-token ?ps :then)
    (parse :mmp/exp ?ps)
    (assoc-in ?ps [:local 0 :elseifs] [])
    (store ?ps :then)
    (if (= :elseif (:tkn ?ps))
      (loop [x ?ps]
        (as-> x ?ps1
          (eat-token ?ps1 :elseif)
          (parse :mmp/exp ?ps1)       ; cond
          (store ?ps1 :elseif-cond)
          (eat-token ?ps1 :then)
          (parse :mmp/exp ?ps1)       ; then
          (update-in ?ps1 [:local 0 :elseifs] conj (->MmElseIf (recall ?ps1 :elseif-cond) (:result ?ps1)))
          (if (= :elseif (:tkn ?ps1)) (recur ?ps1) ?ps1)))
      ?ps)
    (eat-token ?ps :else)
    (parse :mmp/exp ?ps)
    (assoc ?ps :result (->MmIfExp (recall ?ps :condition)
                                  (recall ?ps :then)
                                  (recall ?ps :elseifs)
                                  (:result ?ps)))
    (eat-token ?ps :endif)))

;;; fn-call ::=  <ident> '(' [<exp> ','...]* ')'
(defrecord MmFnCall [fn-name args])
(defparse :mmp/fn-call
  [ps]
  (as-> ps ?ps
    (if (mm-builtin-fns (:tkn ?ps))
      (-> ?ps (store :fn-name :tkn) eat-token)
      (-> (parse :mmp/ident ?ps) (store :fn-name)))
    (eat-token ?ps \()
    (parse-list-terminated ?ps :term-fn #(= % \)) :sep-fn #(= % \,))
    (store ?ps :args)
    (eat-token ?ps \))
    (assoc ?ps :result (->MmFnCall (recall ?ps :fn-name) (recall ?ps :args)))))

;;; function($v,$i,$a) { $v.cbc_InvoicedQuantity < 0 }
;;; ata-fn ::= 'function' '(' <ata-var> [',' <ata-var>]* ')' '{' <exp> '}'
(defrecord MmAtaFn [vars body])
(defparse :mmp/ata-fn
  [ps]
  (as-> ps ?ps
    (eat-token ?ps :function)
    (eat-token ?ps \()
    (parse-list-terminated ?ps :term-fn #{\)} :sep-fn #{\,} :parse-tag :mmp/ata-var)
    (store ?ps :vars)
    (eat-token ?ps \))
    (eat-token ?ps \{)
    (parse :mmp/exp ?ps)
    (store ?ps :body)
    (eat-token ?ps \})
    (assoc ?ps :result (->MmAtaFn (recall ?ps :vars) (recall ?ps :body)))))
