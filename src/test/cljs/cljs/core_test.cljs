;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

(ns cljs.core-test
  (:refer-global :only [Object String])
  (:refer-clojure :exclude [iter])
  (:require [cljs.test :refer-macros [deftest testing is are]]
            [clojure.test.check :as tc]
            [clojure.test.check.clojure-test :refer-macros [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop :include-macros true]
            [clojure.string :as s]
            [clojure.set :as set]
            [goog.object :as gobject]))

(deftest test-metadata
  (testing "Testing metadata"
    (is (= {"x" "y"} (meta ^{"x" "y"} [])))
    ))

(deftest test-fn-with-metadata
  (let [f (fn [x] (* x 2))
        m {:foo "bar"}
        mf (with-meta f m)]
    (testing "Testing functions with metadata"
      (is (nil? (meta f)))
      (is (fn? mf))
      (is (= 4 (mf 2)))
      (is (= 4 (apply mf [2])))
      (is (= (meta mf) m)))))

(deftest test-atoms-and-volatile
  (let [a (atom 0)]
    (testing "Testing basic atom operations"
      (is (= 0 (deref a)))
      (is (= 1 (swap! a inc)))
      (is (= false (compare-and-set! a 0 42)))
      (is (= true (compare-and-set! a 1 7)))
      (is (nil? (meta a)))
      (is (nil? (get-validator a)))))
  (let [a (atom 0)]
    (testing "Testing swap!"
      (is (= 1 (swap! a + 1)))
      (is (= 4 (swap! a + 1 2)))
      (is (= 10 (swap! a + 1 2 3)))
      (is (= 20 (swap! a + 1 2 3 4)))))
  (let [a (atom [1] :validator coll? :meta {:a 1})]
    (testing "Testing atom validators"
      (is (= coll? (get-validator a)))
      (is (thrown? js/Error (reset! a 1)))
      (is (thrown? js/Error (set-validator! a number?)))
      (is (some? (get-validator a)))
      (set-validator! a nil)
      (is (nil? (get-validator a)))
      (let [e1 (ex-info "" {})]
        (try
          (set-validator! a (fn [_] (throw e1)))
          (catch :default e2
            (is (identical? e1 e2)))))
      (is (= {:a 1} (meta a)))
      (alter-meta! a assoc :b 2)
      (is (= {:a 1 :b 2} (meta a)))))
  (let [v (volatile! 1)]
    (testing "Testing volatile"
      (is (volatile? v))
      (is (not (volatile? (atom 1))))
      (is (= 2 (vreset! v 2)))
      (is (= 3 (vswap! v inc)))
      (is (= 3 @v)))))

(deftest test-contains?
  (testing "Testing contains?"
    (is (contains? {:a 1 :b 2} :a))
    (is (not (contains? {:a 1 :b 2} :z)))
    (is (contains? [5 6 7] 1))
    (is (contains? [5 6 7] 2))
    (is (not (contains? [5 6 7] 3)))
    (is (contains? (to-array [5 6 7]) 1))
    (is (contains? (to-array [5 6 7]) 2))
    (is (not (contains? (to-array [5 6 7]) 3)))
    (is (not (contains? nil 42)))
    (is (contains? "f" 0))
    (is (not (contains? "f" 55))))

  (testing "Testing contains? with IAssociative protocol"
    (let [ds (reify
               IAssociative
               (-contains-key? [_ k] (= k :valid)))]
     (is (contains? ds :valid))
     (is (not (contains? ds :invalid))))))

(deftest test-run!
  (testing "Testing run!"
    (let [a (atom 0)]
      (run! (fn [n]
              (swap! a + n))
        (range 5))
      (is (= 10 @a)))
    (is (nil? (run! identity [1])))
    (is (nil? (run! reduced (range))))))

(deftest test-in-operations
  (testing "Testing update-in"
    (is (= {:foo {:bar {:baz 1}}}
          (update-in {:foo {:bar {:baz 0}}} [:foo :bar :baz] inc)))
    (is (= {:foo 1 :bar 2 :baz 10}
          (update-in {:foo 1 :bar 2 :baz 3} [:baz] + 7)))
    (is (= [{:foo 1, :bar 2} {:foo 1, :bar 3}]
          (update-in [{:foo 1 :bar 2}, {:foo 1 :bar 2}] [1 :bar] inc)))
    (is (= [{:foo {:bar 2}} {:foo {:bar 3}}]
          (update-in [{:foo {:bar 2}}, {:foo {:bar 2}}] [1 :foo :bar] inc))))
  (testing "Testing assoc-in"
    (is (= {:foo {:bar {:baz 100}}}
          (assoc-in {:foo {:bar {:baz 0}}} [:foo :bar :baz] 100)))
    (is (= {:foo 1 :bar 2 :baz 100}
          (assoc-in {:foo 1 :bar 2 :baz 3} [:baz] 100)))
    (is (= [{:foo [{:bar 2} {:baz 3}]} {:foo [{:bar 2} {:baz 100}]}]
          (assoc-in [{:foo [{:bar 2} {:baz 3}]}, {:foo [{:bar 2} {:baz 3}]}]
            [1 :foo 1 :baz] 100)))
    (is (= [{:foo 1, :bar 2} {:foo 1, :bar 100}]
          (assoc-in [{:foo 1 :bar 2}, {:foo 1 :bar 2}] [1 :bar] 100))))
  (testing "Testing get-in"
    (is (= 1 (get-in {:foo 1 :bar 2} [:foo])))
    (is (= 2 (get-in {:foo {:bar 2}} [:foo :bar])))
    (is (= 1 (get-in [{:foo 1}, {:foo 2}] [0 :foo])))
    (let [v (reduced 42)]
      (is (= v (get-in {:foo v} [:foo]))))
    (is (= 4 (get-in [{:foo 1 :bar [{:baz 1}, {:buzz 2}]}, {:foo 3 :bar [{:baz 3}, {:buzz 4}]}]
               [1 :bar 1 :buzz]))))
  )

(deftest test-js-clj-conversions
  (testing "Testing JS / CLJS data conversions"
    (testing "js->clj"
      (is (= {"a" 1, "b" 2} (js->clj (js* "{\"a\":1,\"b\":2}"))))
      (is (= {"a" nil} (js->clj (js* "{\"a\":null}"))))
      (is (= {} (js->clj (js* "{}"))))
      (is (= {"a" true, "b" false} (js->clj (js* "{\"a\":true,\"b\":false}"))))
      (is (= {:a 1, :b 2} (js->clj (js* "{\"a\":1,\"b\":2}") :keywordize-keys true)))
      (is (= [[{:a 1, :b 2} {:a 1, :b 2}]]
                (js->clj (js* "[[{\"a\":1,\"b\":2}, {\"a\":1,\"b\":2}]]") :keywordize-keys true)))
      (is (= [[{:a 1, :b 2} {:a 1, :b 2}]]
                (js->clj [[{:a 1, :b 2} {:a 1, :b 2}]])))
      (is (= (js->clj nil) nil))
      (let [map-entry (->MapEntry #js {:foo 1} #js [1 2] nil)]
        (is (= (->MapEntry {"foo" 1} [1 2] nil) (js->clj map-entry)))))
    (testing "clj->js"
      (is (= (clj->js 'a) "a"))
      (is (= (clj->js :a) "a"))
      (is (= (clj->js "a") "a"))
      (is (= (clj->js 1) 1))
      (is (= (clj->js nil) (js* "null")))
      (is (= (clj->js true) (js* "true")))
      (is (goog/typeOf "array" (clj->js [])))
      (is (goog/typeOf "array" (clj->js #{})))
      (is (goog/typeOf "array" (clj->js '())))
      (is (goog/isObject (clj->js {})))
      (is (= (gobject/get (clj->js {:a 1}) "a") 1))
      (is (= (-> (clj->js {:a {:b {{:k :ey} :d}}})
                   (gobject/get "a")
                   (gobject/get "b")
                   (gobject/get "{:k :ey}"))
                "d")))
    (is (= (-> (clj->js {:foo/bar "a"})
               (gobject/get "bar"))
           "a"))
    (is (= (-> (clj->js {:foo/bar "a"} :keyword-fn namespace)
               (gobject/get "foo"))
           "a"))))

(deftest test-delay
  (let [a (atom 0)
        d (delay (swap! a inc))]
    (testing "Testing delay"
      (is (false? (realized? d)))
      (is (zero? @a)) ;; delay hasn't triggered yet
      (is (= 1 @d)) ;; trigger it
      (is (= 1 @a)) ;; make sure side effect has happened
      (is (true? (realized? d)))
      (is (= 1 @d)) ;; body doesn't happen again
      (is (= 1 @a)) ;; atom hasn't changed either
      (is (= (force d) @d))
      (is (= 1 (force 1))))) ;; you can safely force non-delays
  )

(deftest test-hierarchy
  (testing "Testing hierarchy operations"
    (derive ::rect ::shape)
    (derive ::square ::rect)
    (is (= #{:cljs.core-test/shape} (parents ::rect)))
    (is (= #{:cljs.core-test/rect :cljs.core-test/shape} (ancestors ::square)))
    (is (= #{:cljs.core-test/rect :cljs.core-test/square} (descendants ::shape)))
    (is (true? (isa? 42 42)))
    (is (true? (isa? ::square ::shape)))
    (derive ObjMap ::collection)
    (derive cljs.core.PersistentHashSet ::collection)
    (is (true? (isa? ObjMap ::collection)))
    (is (true? (isa? cljs.core.PersistentHashSet ::collection)))
    (is (false? (isa? cljs.core.IndexedSeq ::collection)))
    (isa? js/String js/Object)
    (is (true? (isa? [::square ::rect] [::shape ::shape])))
    ;; ?? (ancestors java.util.ArrayList)
    ;; ?? isa? based dispatch tests
    ))

(defmulti bar (fn [x y] [x y]))
(defmethod bar [::rect ::shape] [x y] :rect-shape)
(defmethod bar [::shape ::rect] [x y] :shape-rect)

;;(bar ::rect ::rect)
;; -> java.lang.IllegalArgumentException:
;;  Multiple methods match dispatch value:
;;  [:cljs.core-test/rect :cljs.core-test/rect] -> [:cljs.core-test/rect :cljs.core-test/shape]
;;  and [:cljs.core-test/shape :cljs.core-test/rect],
;;  and neither is preferred

(deftest test-multimethods-1
  (testing "Testing basic multimethod usage"
    (is (zero? (count (prefers bar))))
    (prefer-method bar [::rect ::shape] [::shape ::rect])
    (is (= 1 (count (prefers bar))))
    (is (= :rect-shape (bar ::rect ::rect)))
    (is (= :rect-shape (apply (-get-method bar [::rect ::shape]) [::rect ::shape])))
    ))

(defmulti nested-dispatch (fn [m] (-> m :a :b)))
(defmethod nested-dispatch :c [m] :nested-a)
(defmethod nested-dispatch :default [m] :nested-default)

(defmulti nested-dispatch2 ffirst)
(defmethod nested-dispatch2 :a [m] :nested-a)
(defmethod nested-dispatch2 :default [m] :nested-default)

(defmulti foo1 (fn [& args] (first args)))
(defmethod foo1 :a [& args] :a-return)
(defmethod foo1 :default [& args] :default-return)

(defmulti area :Shape)
(defn rect [wd ht] {:Shape :Rect :wd wd :ht ht})
(defn circle [radius] {:Shape :Circle :radius radius})
(defmethod area :Rect [r]
    (* (:wd r) (:ht r)))
(defmethod area :Circle [c]
    (*  Math/PI (* (:radius c) (:radius c))))
(defmethod area :default [x] :oops)
(defmulti foo2 (fn []))
(defmethod foo2 :default [] :foo)

(defmulti apply-multi-test (fn ([_] 0) ([_ _] 0) ([_ _ _] 0)))
(defmethod apply-multi-test 0
  ([x] :one)
  ([x y] :two)
  ([x y & r] [:three r]))

;; CLJS-469, helpful exception message on bad dispatch
(defmulti no-dispatch-value :test)

;; custom hierarchy
(def my-map-hierarchy
  (atom (-> (make-hierarchy)
          (derive (type (obj-map)) ::map)
          (derive (type (array-map)) ::map)
          (derive (type (hash-map)) ::map)
          (derive (type (sorted-map)) ::map))))

(defmulti my-map? type :hierarchy my-map-hierarchy)
(defmethod my-map? ::map [_] true)
(defmethod my-map? :default [_] false)

(defmulti foo2' identity)
(defmethod foo2' 0 [x] x)

(def three-levels-h (-> (make-hierarchy)
                        (derive :parent :gparent)
                        (derive :child :parent)))

(defmulti multi-with-h (fn [v] v) :hierarchy #'three-levels-h)
(defmethod multi-with-h :gparent [_] :gparent)
(defmethod multi-with-h :parent [_] :parent)

(deftest test-multimethods-2
  (let [r (rect 4 13)
        c (circle 12)]
    (testing "Testing multimethod edge cases"
      (is (= :nested-a (nested-dispatch {:a {:b :c}})))
      (is (= :nested-a (nested-dispatch2 [[:a :b]])))
      (is (= :a-return (foo1 :a)))
      (is (= :default-return (foo1 1)))
      (is (= 52 (area r)))
      (is (= :oops (area {})))
      ;; CLJS-863
      (is (= :foo (foo2)))
      ;; remove method tests
      (is (= 2 (count (methods bar))))
      (remove-method bar [::rect ::shape])
      (is (= 1 (count (methods bar))))
      (remove-all-methods bar)
      (is (zero? (count (methods bar))))
      (is (= [:three '(2)] (apply apply-multi-test [0 1 2])))
      (is (try
            (no-dispatch-value {:test :test})
            (catch js/Error e
              (not= -1 (.indexOf (.-message e) "cljs.core-test/no-dispatch-value")))))
      (doseq [m [(obj-map) (array-map) (hash-map) (sorted-map)]]
        (is (my-map? m)))
      (doseq [not-m [[] 1 "asdf" :foo]]
        (is (not (my-map? not-m))))
      ;; multimethod hashing
      (is (= foo2' (ffirst {foo2' 1})))
      (is (= :parent (multi-with-h :child)))
)))

(def tmph (make-hierarchy))
(defmulti fooz (fn [a b] (keyword b)) :hierarchy #'tmph)
(defmethod fooz :a [a b] a)
(defmethod fooz :b [a b] b)
(prefer-method fooz :a :b)

(deftest test-cljs-3367-backward-conflict-prefers
  (testing "CLJS-3367: Verify no backward conflict in prefer-method"
    (is (some? (prefer-method fooz :a :b)))))

(deftest test-transducers
  (testing "Testing transducers"
    (is (= (sequence (map inc) (array 1 2 3)) '(2 3 4)))
    (is (= (apply str (sequence (map #(.toUpperCase %)) "foo")) "FOO"))
    (is (== (hash [1 2 3]) (hash (sequence (map inc) (range 3)))))
    (is (= [1 2 3] (sequence (map inc) (range 3))))
    (is (= (sequence (map inc) (range 3)) [1 2 3]))
    (is (= (sequence (remove even?) (range 10)) '(1 3 5 7 9)))
    (is (= (sequence (take 5) (range 10))
          '(0 1 2 3 4)))
    (is (= (sequence (take-while #(< % 5)) (range 10))
          '(0 1 2 3 4)))
    (is (= (sequence (drop 5) (range 10))
          '(5 6 7 8 9)))
    (is (= (sequence (drop-while #(< % 5)) (range 10))
          '(5 6 7 8 9)))
    (is (= (sequence (take-nth 2) (range 10))
          '(0 2 4 6 8)))
    (is (= (sequence (replace {:foo :bar}) '(:foo 1 :foo 2))
          '(:bar 1 :bar 2)))
    (let [ret (into [] (map inc) (range 3))]
      (is (and (vector? ret) (= ret '(1 2 3)))))
    (let [ret (into [] (filter even?) (range 10))]
      (is (and (vector? ret) (= ret '(0 2 4 6 8)))))
    (is (= (map inc (sequence (map inc) (range 3)))
          '(2 3 4)))
    (is (= (sequence (dedupe) [1 1 2 2 3 3])
          '(1 2 3)))
    (is (= (mapcat reverse [[3 2 1 0] [6 5 4] [9 8 7]])
          (range 10)))
    (is (= (sequence (mapcat reverse) [[3 2 1 0] [6 5 4] [9 8 7]])
          (range 10)))
    (is (= (seq (eduction (map inc) [1 2 3])) '(2 3 4)))
    (is (= (seq (eduction (map inc) (map inc) [1 2 3])) '(3 4 5)))
    (is (= (sequence (partition-by #{:split}) [1 2 3 :split 4 5 6])
          '([1 2 3] [:split] [4 5 6])))
    (is (= (sequence (partition-all 3) '(1 2 3 4 5))
          '([1 2 3] [4 5])))
    (is (= (sequence (keep identity) [1 nil 2 nil 3])
          '(1 2 3)))
    (is (= (keep-indexed identity [:foo nil :bar nil :baz])
          (sequence (keep-indexed identity) [:foo nil :bar nil :baz])))
    (let [xform (comp (map inc)
                  (filter even?)
                  (dedupe)
                  (mapcat range)
                  (partition-all 3)
                  (partition-by #(< (apply + %) 7))
                  (mapcat flatten)
                  (random-sample 1.0)
                  (take-nth 1)
                  (keep #(when (odd? %) (* % %)))
                  (keep-indexed #(when (even? %1) (* %1 %2)))
                  (replace {2 "two" 6 "six" 18 "eighteen"})
                  (take 11)
                  (take-while #(not= 300 %))
                  (drop 1)
                  (drop-while string?)
                  (remove string?))
          data (vec (interleave (range 18) (range 20)))]
      (is (= (sequence xform data) '(36 200 10))))
    (let [xf (map #(+ %1 %2))]
      (is (= (sequence xf [0 0] [1 2]) [1 2])))
    (is (= (-> (sequence (map inc) [1 2 3])
             (with-meta {:a 1})
             meta) {:a 1}))
    (let [xf (fn [rf]
               (fn
                 ([] (rf))
                 ([result] (rf result :foo))
                 ([result input] (rf result input))))]
      (is (= (sequence xf [1 2 3]) [1 2 3 :foo]))))
  (testing "CLJS-2258"
    (is (= ["1"] (sequence (map str) (eduction [1]))))))

(deftest test-into+halt-when
  (is (= :anomaly (into [] (comp (filter some?) (halt-when #{:anomaly}))
                    [1 2 3 :anomaly 4])))
  (is (= {:anomaly         :oh-no!,
          :partial-results [1 2]}
        (into []
          (halt-when :anomaly #(assoc %2 :partial-results %1))
          [1 2 {:anomaly :oh-no!} 3 4]))))

(deftest test-reader-literals
  (testing "Testing reader literals"
    (is (= #queue [1] (into cljs.core.PersistentQueue.EMPTY [1])))
    (is (not= #queue [1 2] (into cljs.core.PersistentQueue.EMPTY [1])))
    (is (= #inst "2010-11-12T18:14:15.666-00:00"
          #inst "2010-11-12T13:14:15.666-05:00"))
    (is (= #uuid "550e8400-e29b-41d4-a716-446655440000"
          #uuid "550e8400-e29b-41d4-a716-446655440000"))
    (is (= 42
          (get {#uuid "550e8400-e29b-41d4-a716-446655440000" 42}
            #uuid "550e8400-e29b-41d4-a716-446655440000")))
    ))

(deftest test-uuid
  (testing "Testing UUID"
    (is (= (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")
              (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")))
    (is (not (identical? (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")
                   (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000"))))
    (is (= 42 (get {(cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000") 42}
                    (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")
                    :not-at-all-found)))
    (is (= :not-at-all-found
              (get {(cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000") 42}
                (cljs.core/uuid "666e8400-e29b-41d4-a716-446655440000")
                :not-at-all-found)))
    (is (= -1 (compare (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")
                       (cljs.core/uuid "666e8400-e29b-41d4-a716-446655440000"))))
    (is (=  1 (compare (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")
                       (cljs.core/uuid "550e8400-a29b-41d4-a716-446655440000"))))
    (is (=  0 (compare (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")
                       (cljs.core/uuid "550e8400-e29b-41d4-a716-446655440000")))))
  (testing "UUID hashing"
    (let [id   "550e8400-e29b-41d4-a716-446655440000"
          uuid (cljs.core/uuid id)
          expected (hash id)]
      (is (= expected (hash uuid)))
      (is (= expected (.-__hash uuid))))))

(def constantly-nil (constantly nil))

(deftest some->test
  (is (nil? (some-> nil)))
  (is (= 0 (some-> 0)))
  (is (= -1 (some-> 1 (- 2))))
  (is (nil? (some-> 1 constantly-nil (- 2)))))

(deftest some->>test
  (is (nil? (some->> nil)))
  (is (= 0 (some->> 0)))
  (is (= 1 (some->> 1 (- 2))))
  (is (nil? (some->> 1 constantly-nil (- 2)))))

(deftest cond->test
  (is (= 0 (cond-> 0)))
  (is (= -1 (cond-> 0 true inc true (- 2))))
  (is (= 0 (cond-> 0 false inc)))
  (is (= -1 (cond-> 1 true (- 2) false inc))))

(deftest cond->>test
  (is (= 0 (cond->> 0)))
  (is (= 1 (cond->> 0 true inc true (- 2))))
  (is (= 0 (cond->> 0 false inc)))
  (is (= 1 (cond->> 1 true (- 2) false inc))))

(deftest as->test
  (is (= 0 (as-> 0 x)))
  (is (= 1 (as-> 0 x (inc x))))
  (is (= 2 (as-> [0 1] x
             (map inc x)
             (reverse x)
             (first x)))))

(deftest threading-loop-recur
  (is (nil? (loop []
              (as-> 0 x
                (when-not (zero? x)
                  (recur))))))
  (is (nil? (loop [x nil] (some-> x recur))))
  (is (nil? (loop [x nil] (some->> x recur))))
  (is (= 0 (loop [x 0] (cond-> x false recur))))
  (is (= 0 (loop [x 0] (cond->> x false recur)))))

(defspec boolean-test 10
  (prop/for-all [b gen/boolean]
    (boolean? b)))

(deftest aget-test
  (is (= 11 (aget #js [10 11 12] 1)))
  (is (= 11 (apply aget [#js [10 11 12] 1])))
  (is (= 3 (aget #js [1 2 #js [3 4]] 2 0)))
  (is (= 3 (apply aget [#js [1 2 #js [3 4]] 2 0]))))

(deftest aset-test
  (let [array #js [10 11 12]]
    (is (= 13 (aset array 1 13)))
    (is (= 13 (aget array 1))))
  (let [array #js [10 11 12]]
    (is (= 13 (apply aset [array 1 13])))
    (is (= 13 (aget array 1))))
  (let [array #js [1 2 #js [3 4]]]
    (is (= 13 (aset array 2 0 13)))
    (is (= 13 (aget array 2 0))))
  (let [array #js [1 2 #js [3 4]]]
    (is (= 13 (apply aset [array 2 0 13])))
    (is (= 13 (aget array 2 0)))))

(deftest unchecked-get-test
  (is (= 1 (unchecked-get #js {:a 1} "a")))
  (is (nil? (unchecked-get #js {:a 1} "b")))
  (is (nil? (unchecked-get #js {:a 1} nil))))

(deftest js-invoke-test
  (let [o (doto (js-obj) (gobject/set "my sum" (fn [a b] (+ a b))))]
    (is (= 5 (js-invoke o "my sum" 2 3)))))

(deftest memfn-test
  (let [substr (memfn substr start length)]
    (is (= "cde" (substr "abcdefg" 2 3))))
  (let [trim (memfn trim)]
    (is (= ["abc" "def"] (map trim ["   abc   " "  def   "])))))

;; =============================================================================
;; Tickets

(deftest test-383
  (testing "Testing CLJS-383"
    (let [f1 (fn f1 ([] 0) ([a] 1) ([a b] 2) ([a b c & more] 3))
          f2 (fn f2 ([x] :foo) ([x y & more] (apply f1 y more)))]
      (is (= 1 (f2 1 2))))
    (let [f (fn ([]) ([a & more] more))]
      (is (nil? (f :foo))))
    (is (nil? (array-seq (array 1) 1))))  )

(deftest test-513
  (testing "Testing CLJS-513"
    (let [sentinel (js-obj)]
      (is (identical? sentinel (try ([] 0) (catch js/Error _ sentinel)))))))

(defprotocol IFoo (foo [this]))

(deftest test-reify-meta
  (is (= (meta (with-meta (reify IFoo (foo [this] :foo)) {:foo :bar}))
            {:foo :bar})))

(let [x "original"]
  (defn original-closure-stmt [] x))

(deftest test-401-411
  (let [x "overwritten"]
    (is (= "original" (original-closure-stmt))))
  (is (= "original" (let [x "original"
                               oce (fn [] x)
                               x "overwritten"]
                           (oce)))))

(deftest test-letfn-shadowing
  (letfn [(x [] "original")
          (y [] (x))]
    (let [x (fn [] "overwritten")]
      (is (= "original" (y))))))

(deftest test-459
  (is (= (reduce-kv conj [] (sorted-map :foo 1 :bar 2))
        [:bar 2 :foo 1])))

(deftest test-kv-reduce
  (letfn [(kvr-test [data expect]
            (and
              (= :reduced
                (reduce-kv
                  (fn [_ _ _] (reduced :reduced))
                  [] data))
              (= (sort expect)
                (sort
                  (reduce-kv
                    (fn [r k v] (-> r (conj [k v])))
                    [] data)))))]
    (testing "Testing IKVReduce"
      (doseq [[data expect] [[(obj-map :k0 :v0 :k1 :v1) [[:k0 :v0] [:k1 :v1]]]
                             [(hash-map :k0 :v0 :k1 :v1) [[:k0 :v0] [:k1 :v1]]]
                             [(array-map :k0 :v0 :k1 :v1) [[:k0 :v0] [:k1 :v1]]]
                             [[:v0 :v1] [[0 :v0] [1 :v1]]]]]
        (is (kvr-test data expect)))
      (is (= {:init :val} (reduce-kv assoc {:init :val} nil))))))

(deftest test-data-conveying-exceptions
  (is (= {:foo 1}
             (try (throw (ex-info "asdf" {:foo 1}))
                  (catch ExceptionInfo e
                    (ex-data e)))))
  (is (instance? js/Error (ex-info "asdf" {:foo 1})))
  (is (= (pr-str (ex-info "abc" {:x 1})) "#error {:message \"abc\", :data {:x 1}}"))
  (is (= (pr-str (ex-info "abc" {:x 1} "def")) "#error {:message \"abc\", :data {:x 1}, :cause \"def\"}"))
  (is (= (.toString (ex-info "abc" {:x 1} "def")) "#error {:message \"abc\", :data {:x 1}, :cause \"def\"}"))
  (is (= (str (ex-info "abc" {:x 1} "def")) "#error {:message \"abc\", :data {:x 1}, :cause \"def\"}"))
  (is (not (instance? cljs.core.ExceptionInfo (js/Error.)))))

(deftest test-Throwable->map
  (let [msg-0  "message-0"
        data-0 {:a 0}
        msg-1  "message-1"
        data-1 {:b 1}
        msg-2  "message-2"]
    ;; Check ex-info style error
    (let [ex (ex-info msg-0 data-0)
          m  (Throwable->map ex)]
      (is (= msg-0 (:cause m)))
      (is (= data-0 (:data m)))
      (is (nil? (:trace m)))
      (let [via (:via m)]
        (is (== 1 (count via)))
        ;; Check via 0
        (is (= `ExceptionInfo (:type (nth via 0))))
        (is (= msg-0 (:message (nth via 0))))
        (is (= data-0 (:data (nth via 0))))))
    ;; Check plain js/Error style error
    (let [ex (js/Error. msg-0)
          m  (Throwable->map ex)]
      (is (= msg-0 (:cause m)))
      (is (nil? (:data m)))
      (is (nil? (:trace m)))
      (let [via (:via m)]
        (is (== 1 (count via)))
        ;; Check via 0
        (is (= 'js/Error (:type (nth via 0))))
        (is (= msg-0 (:message (nth via 0))))
        (is (nil? (:data (nth via 0))))))
    ;; Check ex-info style with chain ending in js/Error
    (let [ex (ex-info msg-0 data-0
               (ex-info msg-1 data-1
                 (js/Error. msg-2)))
          m  (Throwable->map ex)]
      (is (= msg-2 (:cause m)))
      (is (nil? (:data m)))
      (is (nil? (:trace m)))
      (let [via (:via m)]
        (is (== 3 (count via)))
        ;; Check via 0
        (is (= `ExceptionInfo (:type (nth via 0))))
        (is (= msg-0 (:message (nth via 0))))
        (is (= data-0 (:data (nth via 0))))
        ;; Check via 1
        (is (= `ExceptionInfo (:type (nth via 1))))
        (is (= msg-1 (:message (nth via 1))))
        (is (= data-1 (:data (nth via 1))))
        ;; Check via 2
        (is (= 'js/Error (:type (nth via 2))))
        (is (= msg-2 (:message (nth via 2))))
        (is (nil? (:data (nth via 2))))))))

(deftest test-2067
  (is (= 0 (reduce-kv
             (fn [x k _]
               (when (zero? k)
                 (reduced k)))
             nil (zipmap (range 17) (repeat 0))))))

(deftest test-435
  (is (= (assoc {} 154618822656 1 261993005056 1)
            {154618822656 1 261993005056 1})))

(deftest test-458
  (is (= (get-in {:a {:b 1}} [:a :b :c] :nothing-there)
        :nothing-there)))

(deftest test-464
  (is (nil? (get-in {:foo {:bar 2}} [:foo :bar :baz]))))

(deftest test-symbol-meta
  (is (= (meta (with-meta 'foo {:tag 'int})) {:tag 'int}))
  (is (= (meta (quote ^{:bar true} foo)) {:bar true}))
  (is (= (meta (quote ^:bar foo)) {:bar true}))
  (is (= (meta (first '[^:bar x])) {:bar true})))

(deftest test-467
  (is (= (reduce-kv + 0 (apply hash-map (range 1000)))
        (reduce + (range 1000)))))

(deftest test-477
  (is (= [js/undefined 1 2] ((fn [& more] more) js/undefined 1 2)))
  (is (= [js/undefined 4 5] ((fn [a b & more] more) 1 2 js/undefined 4 5))))

(deftest test-493
  (is (nil? (get 42 :anything)))
  (is (= (get 42 :anything :not-found) :not-found))
  (is (nil? (first (map get [42] [:anything]))))
  (is (= (first (map get [42] [:anything] [:not-found])) :not-found)))

(deftest test-481
  (let [fs (atom [])]
    (doseq [x (range 4)
            :let [y (inc x)
                  f (fn [] y)]]
      (swap! fs conj f))
    (is (= (map #(%) @fs) '(1 2 3 4)))))

(def exists?-test-val 'foo)

(deftest test-495
  (testing "Testing CLJS-495, exists?"
    (is (false? (exists? js/jQuery)))
    (is (exists? exists?-test-val))))

(deftest test-2764
  (testing "Testing CLJS-2764, exists? on multi-segment symbols"
    (is (false? (exists? this.ns.does.not.exist)))
    (is (true? (exists? cljs.core.first)))
    (is (true? (exists? cljs.core/first)))
    (is (true? (exists? (:foo {:foo 1}))))
    (is (false? (exists? (:foo {}))))))

(deftest test-518
  (is (nil? (:test "test"))))

(deftest test-541
  (letfn [(f! [x] (print \f) x)
          (g! [x] (print \g) x)]
    (is (= "ffgfg"
          (with-out-str
            (instance? Symbol (f! 'foo))
            (max (f! 5) (g! 10))
            (min (f! 5) (g! 10)))))))

(deftest test-582
  (is (= #{1 2} (set [1 2 2])))
  (is (= #{1 2} (hash-set 1 2 2)))
  (is (= #{1 2} (apply hash-set [1 2 2]))))

(deftest test-ordered-set
  (is (= #{1 2} (sorted-set 1 2 2)))
  (is (= [1 2 3] (seq (sorted-set 2 3 1))))
  (is (= #{1 2} (apply sorted-set [1 2 2]))))

(deftest test-3454-conj
  (is (= #{1 2 3} (conj #{1 2} 3)))
  (is (= #{1 2 3} (conj (sorted-set 1 2) 3)))
  (let [s #{1 2}
        ss (sorted-set 1 2)]
    (is (identical? s (conj s 2)))
    (is (identical? ss (conj ss 2)))))

(deftest test-3454-disj
  (is (= #{1 2} (disj #{1 2 3} 3)))
  (is (= #{1 2} (disj (sorted-set 1 2 3) 3)))
  (let [s #{1 2}
        ss (sorted-set 1 2)]
    (is (identical? s (disj s 3)))
    (is (identical? ss (disj ss 3)))))

(deftest test-585
  (is (= (last (map identity (into [] (range 32)))) 31))
  (is (= (into #{} (range 32))
            (set (map identity (into [] (range 32)))))))

(def foo580)
(def foo580 {:a (fn []) :b (fn [] (foo580 :a))})

(deftest test-580
  (is (nil? (((:b foo580))))))

(deftest test-587
  (is (== (first (filter #(== % 9999) (range))) 9999)))

(deftest test-604
  (is (= () (concat nil [])))
  (is (= () (concat [] []))))

(deftest test-600
  (is (= "foobar" (apply str (concat "foo" "bar")))))

(deftest test-608
  (is (= '("") (re-seq #"\s*" ""))))

(deftype KeywordTest []
  ILookup
  (-lookup [o k] :nothing)
  (-lookup [o k not-found] not-found))

(deftest tset-638
  (is (= (:a (KeywordTest.)) :nothing)))

(deftest test-648
  (let [a (reify IHash (-hash [_] 42))
        b (reify IHash (-hash [_] 42))
        s (set (range 128))]
    (testing "Testing CLJS-648 (CLJ-1285)"
      (is (= (-> (conj s a b) transient (disj! a) persistent! (conj a))
             (-> (conj s a b) transient (disj! a) persistent! (conj a)))))))

(deftest test-660
  (testing "Testing CLJS-660, namespace handling"
    (is (= (-> 'a.b keyword ((juxt namespace name))) [nil "a.b"]))
    (is (= (-> 'a.b/c keyword ((juxt namespace name))) ["a.b" "c"]))
    (is (= (-> "a.b" keyword ((juxt namespace name))) [nil "a.b"]))
    (is (= (-> "a.b/c" keyword ((juxt namespace name))) ["a.b" "c"]))))

(deftest test-663
  (testing "Testing CLJS-663, invalid keywords"
    (is (= (keyword 123) nil))
    (is (= (keyword (js/Date.)) nil))))

(deftest test-647
  (let [keys #(vec (js-keys %))
        z "x"]
    (testing "Testing CLJS-647, js-keys"
      (assert (= ["x"]
                (keys (js-obj "x" "y"))
                (keys (js-obj (identity "x") "y"))
                (keys (js-obj z "y")))))))


(def some-x 1)
(def some-y 1)

(deftest test-584
  (is (= (count {some-x :foo some-y :bar}) 1)))

(deftest test-725
  (testing "Testing CLJS-725, drop"
    (is (= (apply vector (drop-while (partial = 1) [1 2 3])) [2 3]))
    (is (= (apply list (drop-while (partial = 1) [1 2 3])) '(2 3)))
    (is (= (set (drop 1 #js [1 2 3])) #{2 3}))))

(deftest test-724
  (is (nil? (first (rest (rest (rest (range 3))))))))

(deftest test-730
  (testing "Testing CLJS-730, object? predicate"
    (is (true? (object? #js {})))
    (is (false? (object? nil)))))

(deftest test-767
  (testing "Testing CLJS-767, invalid assoc"
    (doseq [n [nil "-1" "" "0" "1" false true (js-obj)]]
      (is (= :fail (try (assoc [1 2] n 4)
                        (catch js/Error e :fail))))
      (is (= :fail (try (assoc (subvec [1 2 3] 2) n 4)
                     (catch js/Error e :fail))))
      (is (= :fail (try (assoc (range 1 3) n 4)
                     (catch js/Error e :fail)))))))

(deftest test-768
  (testing "Testing CLJS-768, invalid assoc!"
    (doseq [n [nil "-1" "" "0" "1" false true (js-obj)]]
      (is (= :fail (try (assoc! (transient [1 2]) n 4)
                        (catch js/Error e :fail)))))))

(defn cljs-739 [arr names]
  (let [name (first names)]
    (if name
      (recur (conj arr (fn [] (println name)))
        (rest names))
      arr)))

(deftest test-739
  (testing "Testing CLJS-739, with-out-str"
    (binding [*print-newline* true]
      (is (= (with-out-str (doseq [fn (cljs-739 [] [:a :b :c :d])] (fn)))
          ":a\n:b\n:c\n:d\n")))))

(deftest print-ns-maps
  (testing "Testing CLJS-1786, *print-namespace-maps*"
    (is (= "#:user{:a 1}" (binding [*print-namespace-maps* true] (pr-str {:user/a 1}))))
    (is (= "{:user/a 1}" (binding [*print-namespace-maps* false] (pr-str {:user/a 1}))))))

(deftest test-728
  (testing "Testing CLJS-728, lookup with default"
    (doseq [n [nil "-1" "" "0" "1" false true (js-obj)]]
      (is (nil? (get [1 2] n)))
      (is (= :fail (try (nth [1 2] n) (catch js/Error e :fail))))
      (is (= 4 (get [1 2] n 4)))
      (is (= :fail (try (nth [1 2] n 4) (catch js/Error e :fail))))

      (is (nil? (get (subvec [1 2] 1) n)))
      (is (= :fail (try (nth (subvec [1 2] 1) n) (catch js/Error e :fail))))
      (is (= 4 (get (subvec [1 2] 1) n 4)))
      (is (= :fail (try (nth (subvec [1 2] 1) n 4) (catch js/Error e :fail))))

      (is (nil? (get (transient [1 2]) n)))
      (is (= :fail (try (nth (transient [1 2]) n) (catch js/Error e :fail))))
      (is (= 4 (get (transient [1 2]) n 4)))
      (is (= :fail (try (nth (transient [1 2]) n 4) (catch js/Error e :fail))))

      (is (nil? (get (range 1 3) n)))
      (is (= :fail (try (nth (range 1 3) n) (catch js/Error e :fail))))
      (is (= 4 (get (range 1 3) n 4)))
      (is (= :fail (try (nth (range 1 3) n 4) (catch js/Error e :fail))))))
  )

(def cljs-780 (atom {:foo (with-meta [] {:bar '(1 2 3)})}))

(deftest test-780
  (let [_ (swap! cljs-780 update-in [:foo] vary-meta update-in [:bar] vec)
        x (-> @cljs-780 :foo meta :bar)]
    (testing "Testing CLJS-780, update-in + vary-meta"
      (is (vector? x))
      (is (= x [1 2 3])))) )

(deftest test-782
  (testing "Testing CLJS-782, UUID toString"
    (is (= (.toString #uuid "550e8400-e29b-41d4-a716-446655440000")
          "550e8400-e29b-41d4-a716-446655440000"))))

(deftest test-case-keyword
  (is (= (let [x "a"] (case x :a 1 "a")) "a")))

(deftest test-801
  (testing "Testing CLJS-801, str"
    (is (= "0atrue:key/wordsymb/olfalse[1 2 3 4]1234.56789"
          (str 0 "a" true nil :key/word 'symb/ol false [1 2 3 4] 1234.5678 0x09)))))

(defn case-recur [value]
  (case value
    :a (recur :b)
    :b 0))

(deftest test-812
  (testing "Testing CLJS-812, case with recur"
    (is (= (case-recur :a) 0))))

(deftest test-816
  (testing "Testing CLJS-816, rename-keys"
    (is (= (set/rename-keys {:a "one" :b "two"} {:a :z}) {:z "one" :b "two"}))
    (is (= (set/rename-keys {:a "one" :b "two"} {:a :z :c :y}) {:z "one" :b "two"}))
    (is (= (set/rename-keys {:a "one" :b "two" :c "three"} {:a :b :b :a})
          {:a "two" :b "one" :c "three"}))) )

(deftest test-881
  (testing "Testing CLJS-881, duplicate keys in array maps"
    (is (= [:foo] (keys (apply array-map [:foo 1 :foo 2]))))))

(deftest test-810
  (let [not-strings [true false nil 1 (fn [])]]
    (testing "Testing CLJS-810, exception on bad input to regex fns"
      (is (every? #(= :failed (try (re-find #"." %)
                                   (catch js/TypeError _ :failed))) not-strings))
      (is (every? #(= :failed (try (re-matches #"." %)
                                   (catch js/TypeError _ :failed))) not-strings))
      (is (every? #(= :failed (try (re-find #"nomatch" %)
                                   (catch js/TypeError _ :failed))) not-strings))
      (is (every? #(= :failed (try (re-matches #"nomatch" %)
                                   (catch js/TypeError _ :failed))) not-strings))
      (is (every? #(= :failed (try (re-seq #"." %)
                                   (catch js/TypeError _ :failed))) not-strings))
      (is (every? #(= :failed (try (re-seq #"nomatch" %)
                                   (catch js/TypeError _ :failed))) not-strings)))))

(deftest test-853
  (testing "Testing CLJS-853, function metadata"
    (is (= {:foo true} (meta ^:foo (fn []))))))

(deftest test-807
  (testing "Testing CLJS-807, big int, float, big dec literals"
    (is (= -1 -1N))
    (is (= 9.007199254740996E15 9007199254740995N))
    (is (= 1.5 1.5M))
    (is (= 4.9E-324 5E-324M))))

(deftest test-921-var-meta-name
  (testing "testing CLJS-921, :name var metadata should be unqualified"
    (is (= (-> (var first) meta :name) 'first))))

(deftype MyWatchable []
  IWatchable
  (-notify-watches [this oldval newval])
  (-add-watch [this key f])
  (-remove-watch [this key]))

(deftest test-920-watch-ops-return-ref
  (testing "tesing CLJS-920, add-watch/return-watch should return reference"
    (let [w (MyWatchable.)]
      (is (identical? (add-watch w :foo (fn [])) w))
      (is (identical? (remove-watch w :foo) w)))))

(deftype MyCustomAtom [^:mutable state]
  IDeref
  (-deref [_] state)
  IReset
  (-reset! [_ newval]
    (set! state newval)))

(deftest test-919-generic-cas
  (testing "testing CLJS-919, CAS should on custom atom types"
    (let [a0 (MyCustomAtom. 10)
          a1 (MyCustomAtom. 0)]
      (compare-and-set! a0 0 20)
      (compare-and-set! a1 0 20)
      (is (== @a0 10))
      (is (== @a1 20)))))

(deftest test-map-new-transducers
  (testing "Test distinct, interpose, map-indexed transducers"
    (is (= [1 2 3]
           (transduce (distinct) conj [] [1 1 2 2 3 3])))
    (is (= [1 :foo 2 :foo 3]
           (transduce (interpose :foo) conj [] [1 2 3])))
    (is (= [[0 1] [1 2] [2 3]]
           (transduce (map-indexed (fn [i x] [i x])) conj [] [1 2 3])))))

(defn foo-var [f]
  (fn [x]
    (f x)))

(defn foo-set [x]
  (first x))

(deftest test-cljs-982-var-deref
  (let [f (foo-var #'foo-set)]
    (is (= (f [1 2 3]) 1))
    (set! foo-set (fn [x] :oops))
    (is (= (f [1 2 3]) :oops))))

(deftest test-cljs-993
  (is (nil? (binding [*print-level* 4])))
  (is (= (binding [*print-level* 4] *print-level*) 4))
  (is (nil? (try
              (binding [*print-level* 4]
                (throw (js/Error.)))
              (catch js/Error e
                *print-level*)))))

(defn meta-test-fn
  "A docstring"
  {:foo :bar, :baz 12345, :whatever "String Metadata"}
  [a b]
  (+ a b))

(deftest test-cljs-1046
  (let [m (meta #'meta-test-fn)]
    (is (= "A docstring" (:doc m)))
    (is (= :bar (:foo m)))
    (is (= 12345 (:baz m)))
    (is (= "String Metadata" (:whatever m)))))

(defmulti cljs-1144 identity :default ::default)

(deftest test-cljs-1144
  (is (not= map (dispatch-fn cljs-1144)))
  (is (= identity (dispatch-fn cljs-1144)))
  (is (= ::default (default-dispatch-val cljs-1144))))

(defn foo-1187 [] (print "foo!"))

(defn bar-1187 [] (print "bar!"))

(defn print-foo-1187 [fb]
  (apply
    (case fb
      :foo #'foo-1187
      :bar #'bar-1187) []))

(deftest test-var?
  (is (var? #'inc))
  (is (not (var? 1))))

(deftest test-cljs-1187
  (testing "Internal var nodes analyzed in expression context"
    (is (= (with-out-str (print-foo-1187 :foo))
           "foo!"))))

(deftest test-var-arglists
  (is (= (-> #'first meta :arglists) '([coll])))
  (is (= (-> #'hash-map meta :arglists) '([& keyvals])))
  (is (= (-> #'map meta :arglists)
        '([f] [f coll] [f c1 c2] [f c1 c2 c3] [f c1 c2 c3 & colls]))))

(deftest tagged-literals
  (let [tl (tagged-literal 'x "y")]
    (is (tagged-literal? tl))
    (is (not (tagged-literal? {:tag 'x :form "y"})))
    (is (= (:tag tl) 'x))
    (is (= (:form tl) "y"))
    (is (= tl (tagged-literal 'x "y")))
    (is (not= tl (tagged-literal 'z "y")))
    (is (not= tl (tagged-literal 'x "z")))
    (is (= (hash tl) (hash (tagged-literal 'x "y"))))
    (is (= "#foo [1]" (str (tagged-literal 'foo [1]))))))

(defn- incme []
  (let [incme (fn [a queue & args] (inc a))]
    (incme 1 [1] :color "#fff")))

(deftest test-cljs-1225
  (is (= (incme) 2)))

(defn my-conj
  [acc x]
  (conj acc x))

(deftest test-cljs-1209
  (is (= (reduce my-conj [] (eduction (map identity) [1 2 3]))
         [1 2 3])))

(deftest test-get-with-float
  (is (= (get #js [\h \i] 1.7) \i))
  (is (= (get "hi" 1.7) \i)))

(defn foo-1284
  ([] nil)
  ([x0 & xs] [x0 xs]))

(deftest test-cljs-1284
  (let [xs (IndexedSeq. #js [] 0 nil)
        ys (IndexedSeq. #js [1] 3 nil)]
    (is (nil? (first xs)))
    (is (nil? (seq xs)))
    (is (= (rest xs) ()))
    (is (= (pr-str xs) "()"))
    (is (= (foo-1284 0) [0 nil]))
    (is (= (pr-str (foo-1284 0)) "[0 nil]"))
    (is (zero? (count ys)))
    (is (= (transduce (map inc) conj [] ys) []))))

(deftest test-symbol-from-string
  (let [x (symbol "js/Array")]
    (is (= x 'js/Array))
    (is (= (hash x) (hash 'js/Array)))
    (is (= (namespace x) "js"))
    (is (= (name x) "Array"))))

(deftest test-1276
  (is (= #'first #'first))
  (is (not= #'first #'last)))

(deftest test-1248
  (let [v (vary-meta #'first assoc :foo 'bar)]
    (is (= (-> v meta :foo) 'bar))))

(deftest test-1210
  (is (= ((fn []
            (let [{:keys [arguments]} {}
                  arguments (or arguments [])]
              arguments)))
         [])))

(deftest test-munge-demunge
  (is (= 'cljs.core/first?
         (demunge (munge 'cljs.core/first?)))))

(deftest test-munge
  (is (= "a_b" (munge "a-b")))
  (is (= "a_SLASH_b" (munge "a/b")))
  (is (= "_DOT__DOT_" (munge "..")))
  (is (= "abstract$" (munge "abstract")))
  (is (= 'abc (munge 'abc)))
  (is (= "toString" (munge "toString")))
  (is (= "function$" (munge "function"))))

(deftest test-munge-str
  (is (= "function" (munge-str "function"))))

(defprotocol IFooBar
  (a-method [t]))

(deftest test-cljs-1451
  (is (= "foobar" (a-method (reify
                              IFooBar
                              (cljs.core-test/a-method [_] "foobar"))))))

(deftest test-cljs-1569
  (is (= (meta (with-meta (seq [1 2 3]) {:a 1})) {:a 1})))

(deftest test-cljs-1420
  (is (= :2-arity
         (get-in
           (reify
             ILookup
             (-lookup [o k] :2-arity)
             (-lookup [o k not-found] :3-arity))
           [:foo]))))

(deftest test-cljs-1594
  (is  (not (js/isNaN (hash js/Infinity))))
  (is  (not (js/isNaN (hash js/-Infinity))))
  (is  (not (js/isNaN (hash js/NaN))))
  (is  (=  (hash-set js/Infinity js/-Infinity 0 1 2 3 4 5 6 7 8)
          (set  (keys  (zipmap  [js/Infinity js/-Infinity 0 1 2 3 4 5 6 7 8]  (repeat nil)))))))

(deftest test-cljs-1590
  (is (= [""] (s/split "" #"\n")))
  (is (= [] (s/split "\n\n\n" #"\n")))
  (is (= [""] (s/split-lines "")))
  (is (= [] (s/split-lines "\n\n\n"))))

(deftest test-reductions-obeys-reduced
  (is (= [0 :x]
        (reductions (constantly (reduced :x))
          (range))))
  (is (= [:x]
        (reductions (fn [acc x] x)
          (reduced :x)
          (range))))
  (is (= [2 6 12 12]
        (reductions (fn [acc x]
                      (if (= x :stop)
                        (reduced acc)
                        (+ acc x)))
          [2 4 6 :stop 8 10]))))

(deftest test-cljs-1721
  (is (= 1          (get-in {:a (array 1 2 3 4)} [:a 0] :not-found)))
  (is (= :not-found (get-in {:a (array 1 2 3 4)} [:a 4] :not-found)))
  (is (= "d"        (get-in {:a "data"} [:a 0] :not-found)))
  (is (= :not-found (get-in {:a "data"} [:a 4] :not-found))))

(deftest test-cljs-1739
  (is (= (-> {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9}
           rest rest rest rest rest rest rest rest rest)
         ())))

(deftest test-cljs-1744
  (doseq [i (range 1 64)]
    (let [m (zipmap (range i) (range i))]
      (is (= () (last (take (inc i) (iterate rest m))))))))

(def cljs.core-test/foo-1274 42)

(deftest test-cljs-1274
  (is (= foo-1274 42))
  (is (= cljs.core-test/foo-1274 42)))

(defrecord CLJS1780 [a b c])

(deftest test-cljs-1780
  (let [record (->CLJS1780 1 2 3)]
    (is (= (into #{} (sequence (map identity)
                               record))
           #{[:a 1] [:b 2] [:c 3]}))
    (is (= (into #{} (sequence (map identity)
                               (assoc record :d 4 :e 5)) )
           #{[:a 1] [:b 2] [:c 3] [:d 4] [:e 5]}))))

(deftest test-cljs-1775
  (is (nil? (get "foo" nil)))
  (is (= 42 (get {nil 42} nil) 42))
  (is (= (get #js [\h \i] 1.7 :not-found) \i))
  (is (= (get "hi" 1.7 :not-found) \i)))

(deftest test-cljs-1748
  (is (thrown? js/Error (nth (array 0 1 2)  3)))
  (is (thrown? js/Error (nth (array 0 1 2) -1)))
  (is (= (nth (array 0 1 2)  3 :not-found) :not-found))
  (is (= (nth (array 0 1 2) -1 :not-found) :not-found))

  (is (thrown? js/Error (nth "012"  3)))
  (is (thrown? js/Error (nth "012" -1)))
  (is (= (nth "012"  3 :not-found) :not-found))
  (is (= (nth "012" -1 :not-found) :not-found)))

(let [foo-1536 2]
  (def foo-1536 foo-1536))

(let [foo-1536-2 1]
  (defn foo-1536-2 []
    foo-1536-2))

(deftest test-cljs-1536
  (is (= foo-1536 2))
  (is (= (foo-1536-2) 1))
  ;; these two lines generate a `:redef-in-file` warning, which is caused by `cljs.test/is`
  (is (= ((let [z 1] (defn z [] z))) 1))
  (is (= (let [w 1] ((defn w [] w))) 1)))

(deftest test-cljs-1837
  (testing "halt-when transducer"
    (is (= (transduce (halt-when #{1}) conj [] [5 4 1 2 3])
           1))
    (is (= (transduce (halt-when #{1} (fn [ret input] input)) conj [] [5 4 1 2 3])
           1))
    (is (= (transduce (halt-when #{1} (fn [ret input] ret)) conj [] [5 4 1 2 3])
           [5 4]))
    (is (= (transduce (halt-when #{1} (fn [ret input] (conj ret input))) conj [] [5 4 1 2 3])
           [5 4 1]))
    (is (= (into [] (halt-when #{1} (fn [ret in] (conj ret in))) [2 3 1])
          [2 3 1]))))

(deftest test-cljs-1839
  (let [x #js {:foo (fn [])}
        foo (.-foo x)]
    (is (instance? foo (new foo)))
    (is (instance? foo (foo.)))
    (is (instance? foo (new (.-foo x))))))

(deftest test-cljs-1845
  (let [sv (subvec [0 1 2 3 4 5 7 8 9] 2 6)]
    (is (= [2 3 4 5] sv))
    (is (= [2 3 0 5] (assoc sv 2 0)))
    (is (= [2 3 4 0] (assoc sv 3 0)))
    (is (= [2 3 4 5 0] (assoc sv 4 0)))
    (is (thrown? js/Error (assoc sv 5 0)))
    (is (thrown? js/Error (assoc sv -1 0)))))

(deftest test-cljs-1829
  (is (= (get "0123" -1 :not-found) :not-found))
  (is (= (get #js [0 1 2 3] -1 :not-found) :not-found))
  (is (= (get "0123" nil :not-found) :not-found))
  (is (= (get #js [0 1 2 3] nil :not-found) :not-found)))

(deftest test-cljs-2028
  (let [x (sequence (filter pos?) [1 2 -1])]
    (is (not (realized? x)))
    (is (= x [1 2]))
    (is (realized? x))))

(deftest test-1518
  (testing "Test evaluate expression once - keyword tests"
    (let [m {:a :b
             :b :c}
          x (atom :a)]
      (case (swap! x m) :a 0 :default)
      (is (= :b @x)))))

(deftest test-cljs-2021
  (let [check-if-throws #(try (%) (catch js/Error e :fail))]
    (is (= :fail (check-if-throws #(subvec nil 0 0))))
    (is (= :fail (check-if-throws #(subvec {:foo :bar} 0 1))))
    (is (= :fail (check-if-throws #(subvec '(:foo) 0 1))))
    (is (= :fail (check-if-throws #(subvec #{:foo} 0 1))))))

(deftest test-cljs-2075
  (testing "PersistentTreeMap kv-reduce should honor reduced"
    (let [sm (sorted-map 1 1, 2 2, 3 3, 4 4, 5 5, 6 6, 7 7)]
      (is (= [1 2 3 4] (reduce-kv (fn [m k v] (if (= 5 k) (reduced m) (conj m k))) [] sm))))))

(defrecord CLJS2079 [a b])

(deftest test-cljs-2079
  (testing "Records and maps should not be equal"
    (let [am (array-map :a 1 :b 2)
          hm (hash-map :a 1 :b 2)
          sm (sorted-map :a 1 :b 2)
          r (->CLJS2079 1 2)]
      (is (= am hm sm))

      (is (not= r am))
      (is (not= am r))

      (is (not= r hm))
      (is (not= hm r))

      (is (not= r sm))
      (is (not= sm r)))))

(deftype MapWithNoIKVReduce [backing-map]
  IMap
  (-dissoc [_ _] nil)

  ISeqable
  (-seq [_] (seq backing-map)))

(deftest test-cljs-2083
  (testing "maps which do not implement IKVReduce can be compared"
    (is (true?  (equiv-map (MapWithNoIKVReduce. {:a 1 :b 2 :c 3}) {:a 1 :b 2 :c 3})))
    (is (false? (equiv-map (MapWithNoIKVReduce. {:a 1 :b 2 :c 3}) {:a 1 :b 2 :c 4})))))

(deftest test-cljs-1685
  (testing "nil start or end param throws error"
    (is (= :fail (try (subvec nil nil)
                      (catch js/Error e :fail))))
    (is (= :fail (try (subvec nil 1 nil)
                      (catch js/Error e :fail))))))

(def ^:const cljs-2104 "cljs-2104")

(deftest test-const-emission
  (testing "const exprs emission context, not definition context (CLJS-2104)"
    (is (= cljs-2104 "cljs-2104"))
    (is (= (if-some [x true]
             cljs-2104
             "unreachable")
          "cljs-2104"))))

(deftest test-cljs-2113
  (is (thrown? js/Error (nth (range 2) -2)))
  (is (thrown? js/Error (nth (range 2 1 0) -2)))
  (is (= ::not-found (nth (range 2) -2 ::not-found)))
  (is (= ::not-found (nth (range 2 1 0) -2 ::not-found))))

(deftest test-cljs-2109
  (testing "Syntax quoted dotted symbol without namespace should resolve to itself"
    (is (= 'clojure.core `clojure.core))))

(deftype Partial [f args]
  IFn
  (-invoke [_ & a]
    (apply (apply partial f args) a)))

(deftest test-cljs-2133
  (testing "Invalid variadic IFn implementation should work"
    (let [p (Partial. + [1])]
      (p 2))))

(deftest test-resolve
  (testing "Resolve should return valid var"
    (is (= 1 ((resolve 'first) [1 2 3])))))

(deftest test-cljs-1998
  (testing "printing an Object with a null constructor"
    (is (= "#object[Object]" (pr-str (.create js/Object nil))))))

(deftest test-cljs-2184
  (testing "ns-publics"
    (is (contains? (ns-publics 'clojure.string) 'join))
    (is (not (contains? (ns-publics 'clojure.string) 'replace-all)))
    (is (= (find (ns-publics 'clojure.string) 'join)
          ['join #'clojure.string/join])))
  (testing "ns-imports"
    (is (contains? (ns-imports 'clojure.string) 'StringBuffer))
    (is (= (find (ns-imports 'clojure.string) 'StringBuffer)
          ['StringBuffer goog.string.StringBuffer]))))

(deftest test-cljs-2190
  (binding [*print-namespace-maps* true]
    (testing "printing a javascript map with a slash on keyword"
      (is (= "#js {\"foo/bar\" 33}" (pr-str (doto (js-obj) (gobject/set "foo/bar" 33)))))
      (is (= "#js {\"foo/bar\" #:var{:quux 66}}" (pr-str (doto (js-obj) (gobject/set "foo/bar" {:var/quux 66}))))))))

(def ^:const true-2267 true)
(def ^:const false-2267 false)
(def ^:const nil-2267 nil)
(def ^:const empty-string-2267 "")
(def ^:const non-empty-string-2267 "x")
(def ^:const zero-2267 0)
(def ^:const non-zero-2267 1)

(deftest test-cljs-2267
  (is (= :then (if true-2267 :then :else)))
  (is (= :else (if false-2267 :then :else)))
  (is (= :else (if nil-2267 :then :else)))
  (is (= :then (if empty-string-2267 :then :else)))
  (is (= :then (if non-empty-string-2267 :then :else)))
  (is (= :then (if zero-2267 :then :else)))
  (is (= :then (if non-zero-2267 :then :else))))

(deftest test-cljs-2278
  (is (= "#js {:alpha 1, \"beta gamma\" 2, \"delta/epsilon\" 3}" (pr-str #js {"alpha" 1 "beta gamma" 2 "delta/epsilon" 3})))
  (is (= "#js {\":abc\" 1}" (pr-str #js {":abc" 1})))
  (is (= "#js {\"0abc\" 1}" (pr-str #js {"0abc" 1})))
  (is (= "#js {:abc-def 1}" (pr-str #js {"abc-def" 1})))
  (is (= "#js {:x*+?!-' 1}" (pr-str #js {"x*+?!-'" 1}))))

(deftest test-cljs-2282
  (is (= "#js {:_abc 1}" (pr-str #js {"_abc" 1})))
  (is (= "#js {:*compiler* 1}" (pr-str #js {"*compiler*" 1}))))

(deftest test-cljs-2403
  (are [f k coll expected] (= expected (apply f k coll))
    min-key :x [{:x 1000} {:x 1001} {:x 1002} {:x 1000 :second true}] {:x 1000 :second true}
    max-key :x [{:x 1000} {:x 999} {:x 998} {:x 1000 :second true}] {:x 1000 :second true}))

(deftest swap-vals-returns-old-value
  (let [a (atom 0)]
    (is (= [0 1] (swap-vals! a inc)))
    (is (= [1 2] (swap-vals! a inc)))
    (is (= 2 @a))))

(deftest deref-swap-arities
  (let [a (atom 0)]
    (is (= [0 1] (swap-vals! a + 1)))
    (is (= [1 3] (swap-vals! a + 1 1)))
    (is (= [3 6] (swap-vals! a + 1 1 1)))
    (is (= [6 10] (swap-vals! a + 1 1 1 1)))
    (is (= 10 @a))))

(deftest deref-reset-returns-old-value
  (let [a (atom 0)]
    (is (= [0 :b] (reset-vals! a :b)))
    (is (= [:b 45M] (reset-vals! a 45M)))
    (is (= 45M @a))))

(deftest reset-on-deref-reset-equality
  (let [a (atom :usual-value)]
    (is (= :usual-value (reset! a (first (reset-vals! a :almost-never-seen-value)))))))

(deftest test-cljs-2374
  (is (= "##NaN" (pr-str js/NaN)))
  (is (= "##Inf" (pr-str js/Infinity)))
  (is (= "##-Inf" (pr-str js/-Infinity))))

(deftest test-cljs-2449
  (is (= 1 (let [catch identity] (catch 1))))
  (is (= 1 (let [finally identity] (finally 1)))))

(deftype Foo2407 [x y])
(defrecord Bar2407 [x y])

(deftest test-cljs-2407
  (is (= "Positional factory function for cljs.core-test/Foo2407." (:doc (meta #'->Foo2407))))
  (is (= "Positional factory function for cljs.core-test/Bar2407." (:doc (meta #'->Bar2407))))
  (is (= "Factory function for cljs.core-test/Bar2407, taking a map of keywords to field values." (:doc (meta #'map->Bar2407)))))

(deftest test-cljs-2283
  (is (nil? (doseq []))))

(deftest test-cljs-2453
  (is (= (re-seq #"[Bc]?" "aBcD") '("" "B" "c" "" "")))
  (is (= (re-seq #"[BcD]?$" "aBcD") '("D" "")))
  (is (= (map first (re-seq #"(\d+)" "ClojureScript 1.9.222")) '("1" "9" "222")))
  (is (= (re-seq #"\d+" "a1b2c3d") '("1" "2" "3")))
  (is (= (re-seq #"\d?" "a1b2c3d") '("" "1" "" "2" "" "3" "" "")))
  (is (= (re-seq #"\d*" "a1b2c3d") '("" "1" "" "2" "" "3" "" "")))
  (is (= (re-seq #"\d+" "a1b22c333d") '("1" "22" "333")))
  (is (= (re-seq #"\d?" "a1b22c333d") '("" "1" "" "2" "2" "" "3" "3" "3" "" "")))
  (is (= (re-seq #"\d*" "a1b22c333d") '("" "1" "" "22" "" "333" "" "")))
  (is (= (re-seq #"\w+" "once upon a time") '("once" "upon" "a" "time")))
  (is (nil? (re-seq #"\w+" ""))))

(deftest test-cljs-2001
  (is (map-entry? (MapEntry. :key :val 0)))
  (is (not (map-entry? [:key :val]))))

(deftype Foo2455 []
  ISequential)

(deftest test-cljs-2455
  (is (= :x (nth (eduction [:x]) 0)))
  (is (thrown-with-msg? js/Error #"Index out of bounds" (nth (eduction [:x]) 1)))
  (is (= :x (nth (eduction [:x]) 0 :not-found)))
  (is (= :not-found (nth (eduction [:x]) 1 :not-found)))
  ;; Calling nth on a type satisfying ISequential should attempt coercion
  (is (thrown-with-msg? js/Error #".* is not ISeqable" (nth (->Foo2455) 0))))

(deftest test-cljs-2457
  (is (thrown-with-msg? js/Error #".* is not ISeqable" (seq #js {:a 1 :b 2}))))

(deftest test-cljs-2537
  (is (true?  (contains? (to-array [7 13 41]) -0.5)))
  (is (== 7 (get (to-array [7 13 41]) -0.5)))
  (is (== 7 (get (to-array [7 13 41]) -0.5 :not-found)))
  (is (true? (contains? "ab" -0.5)))
  (is (= \a (get "ab" -0.5)))
  (is (= \a (get "ab" -0.5 :not-found))))

(deftest test-cljs-2538
  (testing "fractional indices in nth on arrays"
    (is (thrown-with-msg? js/Error #"Index out of bounds" (nth (to-array [1 2]) -1)))
    (is (= :not-found (nth (to-array [1 2]) -1 :not-found)))
    (is (== 1 (nth (to-array [1 2]) -0.5)))
    (is (== 1 (nth (to-array [1 2]) -0.5 :not-found)))
    (is (== 1 (nth (to-array [1 2]) 0)))
    (is (== 1 (nth (to-array [1 2]) 0 :not-found)))
    (is (== 1 (nth (to-array [1 2]) 0.5)))
    (is (== 1 (nth (to-array [1 2]) 0.5 :not-found)))
    (is (== 2 (nth (to-array [1 2]) 1)))
    (is (== 2 (nth (to-array [1 2]) 1 :not-found)))
    (is (== 2 (nth (to-array [1 2]) 1.5)))
    (is (== 2 (nth (to-array [1 2]) 1.5 :not-found)))
    (is (thrown-with-msg? js/Error #"Index out of bounds" (nth (to-array [1 2]) 2)))
    (is (= :not-found (nth (to-array [1 2]) 2 :not-found))))
  (testing "fractional indices in nth on strings"
    (is (thrown-with-msg? js/Error #"Index out of bounds" (nth "ab" -1)))
    (is (= :not-found (nth "ab" -1 :not-found)))
    (is (== \a (nth "ab" -0.5)))
    (is (== \a (nth "ab" -0.5 :not-found)))
    (is (== \a (nth "ab" 0)))
    (is (== \a (nth "ab" 0 :not-found)))
    (is (== \a (nth "ab" 0.5)))
    (is (== \a (nth "ab" 0.5 :not-found)))
    (is (== \b (nth "ab" 1)))
    (is (== \b (nth "ab" 1 :not-found)))
    (is (== \b (nth "ab" 1.5)))
    (is (== \b (nth "ab" 1.5 :not-found)))
    (is (thrown-with-msg? js/Error #"Index out of bounds" (nth "ab" 2)))
    (is (= :not-found (nth "ab" 2 :not-found)))))

(deftest test-cljs-2549
  (let [tap (fn [_])]
    (add-tap tap)
    (is (set? @tapset))
    (is (contains? @tapset tap))
    (remove-tap tap)))

(deftest test-cljs-2552
  (is (boolean? (tap> nil))))

;; Delete a bogus property from the beta? fn
;; Without the fix this js-delete form code-gens to code that deletes the alpha? fn:
;;   delete (cljs.core_test.alpha_2585_QMARK_) && (cljs.core_test.beta_2585_QMARK_)["bogus-property"]
(defn ^boolean alpha-2585? [] true)
(defn ^boolean beta-2585? [] true)
(js-delete (and alpha-2585? beta-2585?) "bogus-property")

(deftest test-cljs-2585
  (is (= true ((or int? string?) 1)))
  ;; Make sure we didn't delete the alpha? fn
  (is (some? alpha-2585?)))

(defn fn-2741* ([x]) ([x y]))
(def fn-2741 fn-2741*)

(deftest test-cljs-2741
  (is (thrown-with-msg? js/Error #".*Invalid arity: 0" ((fn ([x]) ([x y])))))
  (is (thrown-with-msg? js/Error #".*Invalid arity: 3" ((fn ([x]) ([x y])) 1 2 3)))
  (is (thrown-with-msg? js/Error #".*Invalid arity: 0" (fn-2741)))
  (is (thrown-with-msg? js/Error #".*Invalid arity: 3" (fn-2741 1 2 3)))
  (is (thrown-with-msg? js/Error #".*Invalid arity: 0" ({})))
  (is (thrown-with-msg? js/Error #".*Invalid arity: 3" ({} 1 2 3))))

(deftest test-cljs-2799
  (is (thrown? js/Error (nth (repeat :x) -1)))
  (is (= ::not-found (nth (repeat :x) -1 ::not-found))))

(comment
  ;; ObjMap
  ;; (let [ks (map (partial str "foo") (range 500))
  ;;       m  (apply obj-map (interleave ks (range 500)))]
  ;;   (assert (instance? cljs.core.ObjMap m))
  ;;   (assert (= 500 (count m)))
  ;;   (assert (= 123 (m "foo123"))))

  ;; vars

  ;; (defn var-test
  ;;   "A docstring"
  ;;   [a b]
  ;;   (+ a b))

  ;; (let [var-meta (meta #'var-test)]
  ;;   (assert (= (:doc var-meta) "A docstring"))
  ;;   (assert (= (:arglists var-meta) '([a b]))))

  )

(deftest uri-predicate
  (testing "Testing uri?"
    (is (not (uri? "http://clojurescript.org")))
    (is (not (uri? 42)))
    (is (not (uri? [])))
    (is (not (uri? {})))
    (is (uri? (goog.Uri. "")))
    (is (uri? (goog.Uri. "http://clojurescript.org")))
    (is (uri? (goog.Uri. "some string")))))

(defrecord CLJS-2787 [])

(deftest test-cljs-2787
  (let [x (map->CLJS-2787 {1 2})
        y (map->CLJS-2787 x)]
    (is (= x y))))

(deftest test-cljs-2807
  (testing "Quoted sets should work"
    (is (macroexpand '(fn [x] #{(into [] x)})))))

(deftest var-desugar-test
  (testing "dotted variable in return position"
    (= cljs.core.PersistentQueue.EMPTY
       ((fn [] cljs.core.PersistentQueue.EMPTY)))
    (= 1
       (let [a #js {:b 1}]
         ((fn [] a.b))))))

(deftest test-cljs-2832
  (is (true? ((comp not empty?) "foo")))
  (is (false? ((comp not empty?) "")))
  (is (thrown? js/Error ((not empty?) "foo")))
  (is (thrown? js/Error ((not empty?) ""))))

(deftest test-cljs-2864
  (is (= "" (str)))
  (is (= "a" (str "a")))
  (is (= "1" (str 1)))
  (is (= "xyzzy" (str "x" "y" "z" "z" "y")))
  (is (= "a1b2c3" (str "a" 1 "b" 2 "c" 3))))

(defn str-fn-2865 []
  "hello")

(deftest test-cljs-2865
  (is (= "ab" (str "a" (let [x true] (when x "b")))))
  (is (= "ab" (str "a" js/undefined "b")))
  (is (= "ab" (str "a" nil "b")))
  (is (= "ahellob" (str "a" (str-fn-2865) "b"))))

(deftest test-cljs-2886
  (is (zero? (count "")))
  (is (== 1 (count "a")))
  (is (zero? (count #js [])))
  (is (== 1 (count #js [1])))
  (is (zero? (count [])))
  (is (== 1 (count [1]))))

(deftest test-cljs-2934
  (let [x (delay 1)]
    (is (= "#object[cljs.core.Delay {:status :pending, :val nil}]" (pr-str x)))
    (force x)
    (is (= "#object[cljs.core.Delay {:status :ready, :val 1}]" (pr-str x)))))

(deftest test-cljs-2943
  (let [m1 {:a 2, :b 3, :c 5}
        m2 {:a 7, :b 11, :d 13, :e 17}
        m3 {:a 19, :d 23, :f 29}
        m4 {:a 28, :b 14, :c 5, :d 36, :e 17, :f 29}
        sorted (fn [m] (into (sorted-map) m))]
    (is (= m4 (merge-with + m1 m2 m3)))
    (is (= m4 (merge-with + (sorted m1) m2 m3)))
    (is (= m4 (merge-with + (sorted m1) (sorted m2) m3)))
    (is (= m4 (merge-with + m1 (sorted m2) m3)))
    (is (= m4 (merge-with + m1 (sorted m2) (sorted m3))))))

(deftest test-cljs-2933
  (is (= "#object[cljs.core.Atom {:val 1}]" (pr-str (atom 1))))
  (is (= "#object[cljs.core.Volatile {:val 2}]" (pr-str (volatile! 2)))))

(deftest test-cljs-2944
  (is (= (symbol :foo/bar) 'foo/bar))
  (is (= (symbol (->Var nil 'bar/foo nil)) 'bar/foo))
  (is (thrown? js/Error (symbol 1))))

(deftest test-cljs-2959
  (is (= {:a true} (meta (sort (with-meta (range 10) {:a true})))))
  (is (= {:a true} (meta (sort-by :a (with-meta (seq [{:a 5} {:a 2} {:a 3}]) {:a true}))))))

(deftest test-cljs-2991
  (let [o (js-obj)]
    (is (object? o))
    (is (empty? (js-keys o))))
  (let [o (js-obj "a" 17)]
    (is (object? o))
    (is (== 1 (count (js-keys o))))
    (is (= "a" (aget (js-keys o) 0)))
    (is (== 17 (gobject/get o "a"))))
  (let [o (js-obj "a" 17 "b" 27)]
    (is (object? o))
    (is (== 2 (count (js-keys o))))
    (is (== 17 (gobject/get o "a")))
    (is (== 27 (gobject/get o "b")))))

(defprotocol ExtMetaProtocol
  :extend-via-metadata true
  (ext-meta-protocol [x]))

(defprotocol NonMetaProtocol
  (non-meta-protocol [x]))

(defrecord SomeMetaImpl [x]
  ExtMetaProtocol
  (ext-meta-protocol [_] x)
  NonMetaProtocol
  (non-meta-protocol [_] x))

(deftest test-cljs-2960
  ;; protocol impl via metadata
  (is (= 1 (ext-meta-protocol (with-meta {} {`ext-meta-protocol (fn [_] 1)}))))
  ;; metadata before actual impl
  (is (= 1 (ext-meta-protocol (with-meta (SomeMetaImpl. 2) {`ext-meta-protocol (fn [_] 1)}))))
  ;; protocol not marked as :extend-via-metadata so fallthrough to no impl
  (is (thrown? js/Error (non-meta-protocol (with-meta {} {`non-meta-protocol (fn [_] 1)}))))
  ;; normal impl call just in case
  (is (= 2 (non-meta-protocol (with-meta (SomeMetaImpl. 2) {`non-meta-protocol (fn [_] 1)})))))

(extend-type PersistentArrayMap
  ExtMetaProtocol
  (ext-meta-protocol [m] 2))

(deftest test-cljs-3313
  (testing "metadata protocol fn takes precedence over direct implementation"
    (= 1 (ext-meta-protocol (with-meta (array-map) {`ext-meta-protocol (fn [_] 1)})))))

(deftest test-cljs-3054
  (testing "`into` behaves the same as Clojure"
    (is (nil? (into nil #{})))
    (is (= '(3 2 1) (into nil [1 2 3]))))
  (testing "calling `set/union` with nilable sets returns a nilable set"
    (is (nil? (set/union #{} nil nil)))))

(deftest test-cljs-3092
  (is (nil? (peek (subvec [] 0))))
  (is (nil? (peek (subvec [1] 1))))
  (is (nil? (peek (subvec [1 2] 0 0))))
  (is (nil? (peek (subvec [1 2] 1 1))))
  (is (nil? (peek (subvec [1 2] 2 2)))))

(deftest test-cljs-3093
  (is (thrown-with-msg? js/Error #"Index out of bounds" (subvec [1 2 3 4] -1)))
  (is (= [1 2 3 4] (subvec [1 2 3 4] -0.9)))
  (is (thrown-with-msg? js/Error #"Index out of bounds" (subvec [1 2 3 4] 2 1)))
  (is (= [] (subvec [1 2 3 4] 1.7 1.3)))
  (is (thrown-with-msg? js/Error #"Index out of bounds" (subvec [1 2 3 4] 0 5)))
  (is (= [1 2 3 4] (subvec [1 2 3 4] 0 4.9))))

(deftest test-cljs-3095
  (let [a #js [:original]
        v (apply vector a)]
    (aset a 0 :modified)
    (is (= :original (v 0)))))

(deftest test-cljs-3119
  (is (= "a" (get "abc" -0.5)))
  (is (nil? (get "abc" -1))))

(deftest test-cljs-3130
  (is (thrown-with-msg? js/Error #"Cannot compare f151d12d-7bd5-4409-9352-5900ee07baf7 to a"
        (compare (uuid "f151d12d-7bd5-4409-9352-5900ee07baf7") "a"))))

(deftest test-cljs-3202
  (is (= :/ (keyword "/")))
  (is (= (hash :/) (hash (keyword "/")))))

(deftest test-cljs-3263
  (is (= "#inst \"0985-04-12T23:20:50.520-00:00\"" (pr-str #inst "0985-04-12T23:20:50.520-00:00")))
  (is (= "#inst \"1970-12-18T23:20:50.520-00:00\"" (pr-str #inst "1970-12-18T23:20:50.520-00:00"))))

(deftest test-cljs-3270
  (is (== 10 (count (range 0 (+ 1 (/ 9)) (/ 9))))))

(deftest test-cljs-3271
  (is (== 0.6 (nth (range 0 1 0.1) 6))))

(defrecord CLJS3305A [])
(defrecord CLJS3305B [a b])

(deftest test-cljs-3305
  (let [empty-basis       (->CLJS3305A)
        nonempty-basis    (->CLJS3305B 1 2)
        empty-extended    (assoc empty-basis :y 1)
        nonempty-extended (assoc nonempty-basis :y 1)]
    (is (false? (contains? empty-basis       :a)))
    (is (true?  (contains? nonempty-basis    :a)))
    (is (false? (contains? nonempty-basis    :c)))
    (is (true?  (contains? empty-extended    :y)))
    (is (false? (contains? empty-extended    :z)))
    (is (true?  (contains? nonempty-extended :a)))
    (is (false? (contains? nonempty-extended :c)))
    (is (true?  (contains? nonempty-extended :y)))
    (is (false? (contains? nonempty-extended :z)))))

(deftest test-cljs-3306
  (let [sv (subvec [0 1 2 3 4] 2 4)]
    (is (true?  (contains? sv 0)))
    (is (false? (contains? sv 0.5)))
    (is (true?  (contains? sv 1)))
    (is (false? (contains? sv 1.5)))
    (is (false? (contains? sv :kw))))
  (let [sv (subvec [0 1 2 3 4] 2 2)]
    (is (false? (contains? sv 0)))))

(deftest test-cljs-3309
  (is (= :ok
         (loop [x 4]
           (if (or (< x 4) (not-any? (fn [y] x) [1]))
             (recur 5)
             :ok))))
  (is (= '([])
         ((fn [s]
            (for [e s :when (and (sequential? e) (every? (fn [x] x) e))]
              e))
          [[]]))))

(deftest test-cljs-3333
  (defonce not-native 17)   ;; Intentionally matching a core name
  (is (== 17 not-native)))

(deftest test-cljs-3334
  (is (exists? /))
  (is (exists? cljs.core//))
  (is (not (exists? cljs.core-test//))))

(deftest test-update-vals
  (let [inm  (with-meta {:a 1 :b 2} {:has :meta})]
    (are [result expr] (= result expr)
      {:a 2 :b 3}   (update-vals inm inc)
      {:has :meta}  (meta (update-vals inm inc))
      {0 2 2 4}     (update-vals (hash-map 0 1 2 3) inc)
      {0 2 2 4}     (update-vals (array-map 0 1 2 3) inc)
      {0 2 2 4}     (update-vals (sorted-map 2 3 0 1) inc))))

(deftest test-update-keys
  (let [inm  (with-meta {:a 1 :b 2} {:has :meta})]
    (are [result expr] (= result expr)
      {"a" 1 "b" 2} (update-keys inm name)
      {:has :meta}  (meta (update-keys inm name))
      {1 1 3 3}     (update-keys (hash-map 0 1 2 3) inc)
      {1 1 3 3}     (update-keys (array-map 0 1 2 3) inc)
      {1 1 3 3}     (update-keys (sorted-map 2 3 0 1) inc))))

(deftest test-cljs-3363
  (is (= {}
        (reduce-kv #(assoc %1 %3 %2) {} nil)))
  (is (= {1 :a 2 :b}
        (reduce-kv #(assoc %1 %3 %2) {} (seq {:a 1 :b 2})))))

(defn cljs-3386-test-fn
  ([x] x) ([_ _ & zs] zs))

(deftest test-cljs-3386
  (is (nil? (cljs-3386-test-fn 1 2)))
  (is (= '(3 4) (cljs-3386-test-fn 1 2 3 4))))

(deftest test-cljs-3400
  (testing "macroexpanding non-seqs should work"
    (is (true? (macroexpand '(and))))
    (is (nil? (macroexpand '(or))))))

(deftest test-cljs-3395
  (testing "(set! foo -bar baz) pattern"
    (let [a #js {}]
      (set! a -x false)
      (is (false? (.-x a))))))

(deftest test-cljs-3406
  (testing "ISwap/IReset protocols"
    (let [a (atom {:x 0})
          c (reify
              IDeref
              (-deref [_]
                (:x @a))

              ISwap
              (-swap! [o f]
                (:x (swap! a update :x f)))
              (-swap! [o f x]
                (:x (swap! a update :x f x)))
              (-swap! [o f x y]
                (:x (swap! a update :x f x y)))
              (-swap! [o f x y zs]
                (:x (swap! a #(apply update % :x f x y zs))))

              IReset
              (-reset! [o new-value]
                (:x (swap! a assoc :x new-value))))]
      (is (= 0 @c))
      (is (= 1 (swap! c inc)))
      (is (= 1 @c))
      (is (= 2 (swap! c + 1)))
      (is (= 2 @c))
      (is (= 5 (swap! c + 1 2)))
      (is (= 5 @c))
      (is (= 11 (swap! c + 1 2 3)))
      (is (= 11 @c))
      (is (= 0 (reset! c 0)))
      (is (= 0 @c))

      (is (= [0 1] (swap-vals! c inc)))
      (is (= 1 @c))
      (is (= [1 2] (swap-vals! c + 1)))
      (is (= 2 @c))
      (is (= [2 5] (swap-vals! c + 1 2)))
      (is (= 5 @c))
      (is (= [5 11] (swap-vals! c + 1 2 3)))
      (is (= 11 @c))
      (is (= [11 0] (reset-vals! c 0)))
      (is (= 0 @c)))))

(defn test-keys [& {:as opts, :keys [a b]}]
  [a b opts])

(deftest test-cljs-3299-trailing-keys
  (testing "verify proper handling of trailing keys"
    (is (= (test-keys :a 1, :b 2)
           [1 2 {:a 1, :b 2}]))
    (is (= (test-keys {:a 1, :b 2})
           [1 2 {:a 1, :b 2}]))
    (is (= (test-keys {:a 1, :b 2, :c 3})
           [1 2 {:a 1, :b 2, :c 3}]))
    (is (= (test-keys :d 4 {:a 1, :b 2, :c 3})
           [1 2 {:d 4, :a 1, :b 2, :c 3}]))))

(deftest test-str_
  (is (= "" (apply cljs.core/str_ nil)))
  (is (= "" (apply cljs.core/str_ [])))
  (is (= "1" (apply cljs.core/str_ 1 [])))
  (is (= "12" (apply cljs.core/str_ 1 [2])))
  (is (= "1two:threefour#{:five}[:six]#{:seven}{:eight :nine}"
         (apply cljs.core/str_ 1 ["two" :three 'four #{:five} [:six] #{:seven} {:eight :nine}])))
  (is (= "1234" (apply cljs.core/str_ 1 2 [3 4]))))

(deftest test-cljs-3452
  (let [obj #js {:valueOf (fn [] "dude")
                 :toString (fn [] "correct")}
        str-fn (fn [x y]
                 (str x obj y "\"foobar\"" 1 :foo nil))]
    (testing "object is stringified using toString"
      (is (= "correct6\"foobar\"1:foo" (str-fn nil (+ 1 2 3)))))))

(def test-cljs-3472-var nil)
(deftest test-cljs-3472
  (set! test-cljs-3472-var "dude")
  (is (= "dude" (str test-cljs-3472-var))))

(deftest test-cljs-3425
  (testing "Incorrect min/max handling of ##NaN"
    (is (NaN? (min ##NaN 1)))
    (is (NaN? (min 1 ##NaN)))
    (is (NaN? (max ##NaN 1)))
    (is (NaN? (max 1 ##NaN)))))

(deftest test-static-props-methods
  (is (= [] PersistentVector/EMPTY))
  (let [f String/fromCharCode]
    (is (= "A" (f 65)))))

(deftest test-new-method
  (let [f Object/new]
    (some? (f))))

(deftest test-instance-method-new
  (is (= ["FOO" "BAR" "BAZ"]
         (map String/.toUpperCase ["foo" "bar" "baz"]))))

(deftest test-cljs-3415
  (let [a 1 b 1]
    (is (thrown? js/Error #{a b}))))

(deftest test-req!
  (let [m {:a 1, :b 2, :f nil, :g false, nil "nil"}]
    (is (thrown? js/Error (req! m :e)))
    (are [x y] (= x y)
         (req! m :a)  1
         (req! m nil) "nil"
         (req! m :b)  2
         (req! m :f)  nil)))

(deftest test-select-keys
  (are [x y] (= x y)
    (select-keys {:a 1 :b 2 :c nil} [:a :c :d]) {:a 1 :c nil}
    (select-keys nil [:a]) {}
    (select-keys #{:a :b} [:a :c]) {:a :a}))

(deftest selector-test
  (let [sample-map {:a 1 :b 2 :c 3 :d 4
                    :e 5
                    ::x 10000
                    :nested {:aa 1 'saa 10}}]

    ;; these are compile time
    #_(testing "error cases"
        (is (thrown? js/Error (selector {:keys [a b]})))
        (is (thrown? js/Error (selector sample-map)))
        (is (thrown? js/Error (selector nil)))
        (is (thrown? js/Error (selector {}))))

    (testing "single directives return their values directly"
      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel})]
        (is (= {:a 1 :b 2 :c 3 :d 4}
               (ex1 sample-map)))

        (testing "checked keys without :missing should throw"
          (is (thrown? js/Error (ex1 (dissoc sample-map :d)))))

        (testing ":select with :or"
          (let [ex1 (selector {:keys [a b & :c :z]
                               :keys! [d]
                               :select keys-sel
                               :or {:z 42}})]
            (is (= {:a 1 :b 2 :c 3 :d 4 :z 42}
                   (ex1 sample-map))))))

      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :all keys-all})]
        (is (= sample-map (ex1 sample-map))))

      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :missing keys-missing})]
        (is (nil? (ex1 sample-map)))
        (is (= {:d nil} (ex1 (dissoc sample-map :d)))))

      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :excess keys-excess})]
        (is (= (dissoc sample-map :a :b :c :d) (ex1 sample-map)))))

    (testing ":select plus :missing, but nothing missing"
      (let [ex2 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel
                           :missing keys-missing})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}}
               (ex2 sample-map)))))

    (testing ":select plus :all"
      (let [ex3 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel
                           :missing keys-missing
                           :all keys-all})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}
                :all sample-map}
               (ex3 sample-map)))))

    (testing ":select, :all, and :excess"
      (let [ex4 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel
                           :missing keys-missing
                           :all keys-all
                           :excess keys-excess})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}
                :excess (dissoc sample-map :a :b :c :d)
                :all sample-map}
               (ex4 sample-map)))
        (testing "plus :missing"
          (is (= {:d nil}
                 (:missing (ex4 (dissoc sample-map :d))))))))

    (testing "directive names bound to _"
      (let [ex_ (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select _
                           :missing _
                           :all _
                           :excess _})]
        (is (= {:select {:a 1 :b 2 :c 3 :d 4}
                :excess (dissoc sample-map :a :b :c :d)
                :all sample-map}
               (ex_ sample-map)))))

    (testing "nested :select"
      (let [exnest (selector {{aa :aa saa 'saa
                               :select nest-sel} :nested
                              aqx ::x
                              :select tl-sel})]
        (is (= {::x 10000 :nested {:aa 1 'saa 10}}
               (exnest sample-map)))))

    (testing "nested selection behavior with _ bindings"
      (let [exnest_ (selector {{aa :aa saa 'saa
                                :select _} :nested
                               aqx ::x
                               :select _})]
        (is (= {::x 10000 :nested {:aa 1 'saa 10}}
               (exnest_ sample-map)))))))

(deftest test-merge-deep
  ;; 0 arity
  (is (nil? (merge-deep)))

  ;; 1 arity
  (is (nil? (merge-deep nil)))
  (is (= {:a 1} (merge-deep {:a 1})))

  ;; 2 arity
  (are [expected x y] (= expected (merge-deep x y))
    nil nil nil
    {} {} nil
    {} nil {}
    ;; latter value wins at same key if not both maps
    {:a 1} {:a 1} nil ;; non-map + missing
    {:a 1} nil {:a 1} ;; missing + non-map
    {:a nil} {:a 1} {:a nil} ;; non-map + nil
    {:a 1} {:a nil} {:a 1} ;; nil + non-map
    {:a 2} {:a 1} {:a 2} ;; non-map + non-map
    {:a {:x 1}} nil {:a {:x 1}} ;; missing + map
    {:a {:x 1}} {:a {:x 1}} nil ;; map + missing
    {:a {:x 1}} {:a nil} {:a {:x 1}} ;; nil + map
    {:a nil} {:a {:x 1}} {:a nil} ;; map + nil
    {:a {:x 2}} {:a {:x 1}} {:a {:x 2}} ;; map + map
    ;; more nesting
    {:a {:b {:c 2}}} {:a {:b {:c 1}}} {:a {:b {:c 2}}}
    ;; vector is associative, but not a map - first arg dominates
    [:c :d] [:a :b] {0 :c 1 :d}
    {0 :a 1 :b} {0 :c 1 :d} [:a :b])

  ;; 3 arity
  (are [expected x y z] (= expected (merge-deep x y z))
    nil nil nil nil
    {} {} nil nil
    ;; missing
    {:a 3} nil {:a 2} {:a 3}
    {:a 3} {:a 1} nil {:a 3}
    {:a 2} {:a 1} {:a 2} nil
    ;; nil
    {:a 3} {:a nil} {:a 2} {:a 3}
    {:a nil} {:a 1} {:a 2} {:a nil}
    ;; non-maps
    {:a 3} {:a 1} {:a 2} {:a 3}
    ;; mix - last wins
    {:a nil} {:a 1} {:a {:x 1}} {:a nil}
    ;; maps
    {:a {:x 3}} {:a {:x 1}} {:a {:x 2}} {:a {:x 3}}))

(deftest test-merge-deep-with
  (are [expected x y] (= expected (merge-deep-with vector x y))
    {:a nil} nil {:a nil}
    {:a 1} nil {:a 1}
    {:a [1 nil]} {:a 1} {:a nil}
    {:a [1 2]} {:a 1} {:a 2})
  (let [vectorizer (fn [x y] (if (vector? x) (conj x y) [x y]))]
    (are [expected x y z] (= expected (merge-deep-with vectorizer x y z))
      {:a [1 2 3]} {:a 1} {:a 2} {:a 3}
      {:a [1 2]} {:a 1} {:a 2} nil)))

(deftest test-assoc-some
  (testing "if v is nil, assoc-some returns the input map (identical)"
    (doseq [m [nil {} {:x 1}]]
      (is (identical? m (assoc-some m :a nil)))
      (is (identical? m (assoc-some m :a nil :b nil :c nil)))))
  (testing "if v is not nil, result is same as assoc"
    (doseq [m [nil {} {:x 1}]
            kvs [[:a 1] [:a false] [:a 1 :b 2] [:a 1 :b 2 :c 3]]]
      (is (= (apply assoc m kvs) (apply assoc-some m kvs)))))
  (testing "mix of nil and non-nil vs"
    (is (= {:x 1 :a 1 :d false} (assoc-some {:x 1} :a 1 :b nil :c nil :d false)))))

(deftest test-nthnext+rest-on-0
  (are [coll]
       (and (= (seq coll) (nthnext coll 0))
            (= coll       (nthrest coll 0)))
    nil
    ""
    ()
    '(0)
    []
    [0]
    #{}
    {}
    {:a 1}
    (range 5)))

(deftest test-nthnext+rest-on-pos
  (are [coll n nthnext-expected nthrest-expected]
      (and (= nthnext-expected (nthnext coll n))
        (= nthrest-expected (nthrest coll n)))

      ;coll  n  nthnext  nthrest
      nil    1  nil      ()
      "abc"  1  '(\b \c) '(\b \c)
      "abc"  3  nil      ()
      "abc"  4  nil      ()
      ()     1  nil      ()
      '(1)   1  nil      ()
      '(1)   2  nil      ()
      '(())  1  nil      ()
      #{}    1  nil      ()
      {:a 1} 1  nil      ()
      []     1  nil      ()
      [0]    1  nil      ()
      [0]    2  nil      ()
      [[] 2 nil] 1 '(2 nil) '(2 nil)
      [[] 2 nil] 2 '(nil) '(nil)
      [[] 2 nil] 3 nil ()
      (sorted-set 1 2 3)     2 '(3)      '(3)
      (sorted-map :a 1 :b 2) 1 '([:b 2]) '([:b 2])
      (into-array [])        1 nil       ()
      (into-array [1])       1 nil       ()
      (range 5)              3 '(3 4)    '(3 4)
      (range 5)              5 nil       ()))
