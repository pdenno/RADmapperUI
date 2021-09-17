((nil  (cider-default-cljs-repl . shadow)
       (cider-shadow-default-options . "main")
       (cider-shadow-watched-builds . ("main")); Can have multiple here
       (cider-clojure-cli-global-options . "-M:dev:datomic:cider"))) ; This one useless.
;;; The nil without the dot is from https://docs.cider.mx/cider/basics/clojurescript
;;; In other places there is a dot and then extra parentheses around the commands. 



