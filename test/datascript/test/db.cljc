(ns datascript.test.db
  (:require
    [clojure.data]
    [clojure.test :as t :refer [is are deftest testing]]
    [datascript.core :as d]
    [datascript.db :as db :refer [defrecord-updatable]]))

;;
;; verify that defrecord-updatable works with compiler/core macro configuration
;; define dummy class which redefines hash, could produce either
;; compiler or runtime error
;;
(defrecord-updatable HashBeef [x]
  #?@(:cljs [IHash                (-hash  [hb] 0xBEEF)]
      :clj  [clojure.lang.IHashEq (hasheq [hb] 0xBEEF)]))

(deftest test-defrecord-updatable
  (is (= 0xBEEF (-> (map->HashBeef {:x :ignored}) hash))))


;; whitebox test to confirm that hash cache caches
(deftest test-db-hash-cache
  (let [db (d/empty-db)]
    (is (= 0         @(.-hash db)))
    (let [h (hash db)]
      (is (= h @(.-hash db))))))

(defn- now []
  #?(:clj  (System/currentTimeMillis)
     :cljs (.getTime (js/Date.))))

(deftest test-uuid
  (let [now-ms (loop []
                 (let [ts (now)]
                   (if (> (mod ts 1000) 900) ;; sleeping over end of a second
                     (recur)
                     ts)))
        now    (int (/ now-ms 1000))]
    (is (= (* 1000 now) (d/squuid-time-millis (d/squuid))))
    (is (not= (d/squuid) (d/squuid)))
    (is (= (subs (str (d/squuid)) 0 8)
          (subs (str (d/squuid)) 0 8)))))

(deftest test-diff
  (is (= [[(d/datom 1 :b 2) (d/datom 1 :c 4) (d/datom 2 :a 1)]
          [(d/datom 1 :b 3) (d/datom 1 :d 5)]
          [(d/datom 1 :a 1)]]
        (clojure.data/diff
          (-> (d/empty-db) (d/db-with [{:a 1 :b 2 :c 4} {:a 1}]))
          (-> (d/empty-db) (d/db-with [{:b 3 :d 5}]) (d/db-with [{:db/id 1 :a 1}]))))))

#?(:cljs
   (deftest test-upper-bound-datoms
     (let [a    (d/datom db/emax :u "last" db/txmax)
           b    (d/datom db/emax :u "last" db/txmax false)
           low  (d/datom 1 :u "first")
           high (d/datom 2 :u "next" db/txmax)
           data (d/init-db [low high a] {:u {:db/index true}})]
       (doseq [row [a b high (d/datom db/emax :u "last")]]
         (is (db/datom? row))
         (is (identical? db/Datom (type row)))
         (is (= 0 (db/datom-get-idx row))))
       (is (= [db/emax :u "last" db/txmax true] (vec a)))
       (is (= [db/emax :u "last" db/txmax false] (vec b)))
       (is (= a b))
       (is (= (hash a) (hash b)))
       (db/datom-set-idx a 123)
       (is (= 123 (db/datom-get-idx a)))
       (is (= 0 (db/datom-get-idx b)))
       (is (= [low high a] (vec (d/datoms data :eavt))))
       (is (= [low high a] (vec (d/datoms data :aevt :u))))
       (is (= [low a high] (vec (d/datoms data :avet :u))))
       (is (= a (d/find-datom data :eavt db/emax)))
       (is (= a (d/find-datom data :avet :u "last")))
       (is (= high (d/find-datom data :eavt 2 :u "next" db/txmax))))))

#?(:cljs
   (deftest test-compact-datoms
     (let [width (fn [d] (alength (js/Object.keys d)))
           a     (d/datom 1 :a "x")
           b     (d/datom 1 :a "x" (inc db/tx0) false)
           db    (d/init-db [a] {:a {:db/index true}})
           tx    (d/with db [[:db/add 1 :a "y"]])
           after (:db-after tx)]
       (is (= [1 :a "x" db/tx0 true] (vec a)))
       (is (= [1 :a "x" (inc db/tx0) false] (vec b)))
       (is (= a b))
       (is (= (hash a) (hash b)))
       (is (= :ok (get (hash-map a :ok) b)))
       (is (= (:tx-data tx) [(d/datom 1 :a "x") (d/datom 1 :a "y")]))
       (is (= [false true] (mapv :added (:tx-data tx))))
       (is (= "y" (:v (d/find-datom after :avet :a "y"))))
       (is (= (hash after) (hash (d/init-db (:eavt after) (:schema after)))))
       (doseq [row (concat [a b (assoc a :v 2)] (:tx-data tx) (:eavt after))]
         (is (d/datom? row))
         (is (identical? db/Datom (type row)))
         (is (= 5 (width row)))
         (let [h (hash row)]
           (db/datom-set-idx row 42)
           (is (= h (hash row)))
           (is (= 42 (db/datom-get-idx row)))
           (is (= 5 (width row))))))))

#?(:cljs
   (deftest test-legacy-datom-constructor
     (let [a (d/datom 1 :x 5)
           b (db/Datom. 1 :x 5 db/tx0 0 0)
           c (db/->Datom 1 :x 5 db/tx0 0 0)]
       (is (= a b c a))
       (is (= (hash a) (hash b) (hash c)))
       (is (= 1 (count (set [a b c]))))
       (is (= (pr-str a) (pr-str b) (pr-str c))))))

#?(:cljs
   (deftest test-compact-id-boundaries
     (let [f64 (js/Float64Array. #js [3 536870918])
           row (d/datom (aget f64 0) :x 1 (aget f64 1))]
       (is (= [3 :x 1 536870918 true] (vec row)))
       (is (= 5 (alength (js/Object.keys row)))))
     (doseq [n [0 1 -1 1073741823 -1073741824 1073741824 -1073741825
                db/emax (- db/txmax) 4294967297 0.5 nil (js/Number "-0")]]
       (let [row (d/datom n :x "x" n)]
         (is (js/Object.is n (.-e ^db/Datom row)))
         (is (js/Object.is n (.-tx ^db/Datom row)))))))

#?(:cljs
   (deftest test-datom-hash-matches-core
     (let [values [nil true false :thing 'sym [] {:k [1 2]} #{:x :y} (->HashBeef 1)
                   (js/Date. 1722800000000) (js/Number "-0") 0 1 -1
                   -2147483648 -2147483647 -2147483646 2147483646 2147483647 2147483648
                   -4294967297 4294967297 1722800000000 js/Number.MAX_SAFE_INTEGER
                   js/Number.MIN_SAFE_INTEGER (inc js/Number.MAX_SAFE_INTEGER)
                   0.125 -1.25 ##NaN ##Inf ##-Inf
                   "" "constructor" "toString" "__proto__" "Aa" "BB" "a\u0000b"
                   "e\u0301" "é" "📎漢字" (js/String.fromCharCode 0xD800)
                   (.repeat "long text " 500)]]
       (doseq [e [0 1 -1 -1073741824 1073741823 1073741824 db/emax]
               a [:block/string "name"]
               v values]
         (let [ref (-> (hash e) (hash-combine (hash a)) (hash-combine (hash v)))
               row (d/datom e a v)
               raw (db/Datom. e a v db/tx0 0 0)]
           (is (= ref (hash row) (hash raw)))
           (db/datom-set-idx row 41)
           (is (= ref (hash row) (hash (d/datom e a v (inc db/tx0) false)))))))))

#?(:cljs
   (deftest test-db-hash-reuses-index
     (let [calls (volatile! 0)
           value (reify IHash (-hash [_] (vswap! calls inc) 97))
           data  (d/init-db [(d/datom 1 :v value)])
           index (:eavt data)]
       (vreset! calls 0)
       (let [h (hash data)]
         (is (= 1 @calls))
         (is (= h (hash data)))
         (is (= h (hash-combine (hash (:schema data)) (hash index))))
         (is (= 1 @calls))
         (let [changed (d/with-schema data {:v {:db/cardinality :db.cardinality/one}})]
           (is (identical? index (:eavt changed)))
           (is (= (hash-combine (hash (:schema changed)) (hash index)) (hash changed)))
           (is (= 1 @calls)))))))

#?(:cljs
   (deftest test-hashed-database-versions
     (let [a (d/db-with (d/empty-db) [[:db/add 1 :name "Ada"] [:db/add 2 :n 42]])
           b (d/db-with a [[:db/add 1 :name "Bea"]])
           c (d/db-with b [[:db/retract 2 :n 42]])
           d (d/db-with c [[:db/add 2 :n 42] [:db/add 1 :name "Ada"]])
           h (hash-map a :a b :b c :c)]
       (doseq [db [a b c d]]
         (let [copy (d/init-db (mapv (fn [r] (db/Datom. (:e r) (:a r) (:v r) (:tx r) 0 0))
                                     (:eavt db)) (:schema db))
               view (d/filter db (fn [_ _] true))]
           (is (= db copy view))
           (is (= (hash db) (hash copy) (hash view)))
           (is (= (get h db) (get h copy) (get h view)))))
       (is (= a d))
       (is (= :a (get h d)))
       (is (= 3 (count (hash-set a b c d)))))))

#?(:cljs
   (deftest test-compact-hash-attributes
     (doseq [e [-1073741824 -1 0 1 1073741823 1073741824 db/emax]
             a [:x (keyword "dynamic" "name") "x" "constructor" nil 17 (->HashBeef 7)]]
       (let [compact (d/datom e a "A")
             legacy  (db/Datom. e a "A" db/tx0 0 0)
             ref     (-> (hash e) (hash-combine (hash a)) (hash-combine (hash "A")))]
         (is (= ref (hash compact) (hash legacy)))
         (is (= :found (get (hash-map compact :found) legacy)))))))
