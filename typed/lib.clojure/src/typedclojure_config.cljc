{:ann [typed.ann.clojure]
 :ext [#?(:clj typed.clj.ext.clojure.core
          :cljs typed.cljs.ext.cljs.core)
      #?@(:clj [typed.clj.ext.clojure.test])]}
