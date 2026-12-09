;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

(ns cljs.destructuring-test
  (:refer-global :only [Error])
  (:refer-clojure :exclude [iter])
  (:require [cljs.test :refer-macros [deftest testing is are]]
            [clojure.string :as s]
            [clojure.set :as set]))

(deftest test-destructuring
  (testing "Testing destructuring"
    (is (= [2 1] (let [[a b] [1 2]] [b a])))
    (is (= #{1 2} (let [[a b] [1 2]] #{a b})))
    (is (= [1 2] (let [{a :a b :b} {:a 1 :b 2}] [a b])))
    (is (= [1 2] (let [{:keys [a b]} {:a 1 :b 2}] [a b])))
    (is (= [1 2 [1 2]] (let [[a b :as v] [1 2]] [a b v])))
    (is (= [1 42] (let [{:keys [a b] :or {b 42}} {:a 1}] [a b])))
    (is (= [1 nil] (let [{:keys [a b] :or {c 42}} {:a 1}] [a b])))
    (is (= [2 1] (let [[a b] '(1 2)] [b a])))
    (is (= {1 2} (let [[a b] [1 2]] {a b})))
    (is (= [2 1] (let [[a b] (seq [1 2])] [b a])))
    (testing "namespaced keys"
      (let [{:keys [:a :b]} {:a 1 :b 2}]
        (testing "basic"
          (is (= 1 a))
          (is (= 2 b))))
      (let [{:keys [:a/b :c/d]} {:a/b 1 :c/d 2}]
        (testing "keyword syntax"
          (is (= 1 b))
          (is (= 2 d))))
      (let [{:keys [a/b c/d]} {:a/b 1 :c/d 2}]
        (testing "symbol syntax"
          (is (= 1 b))
          (is (= 2 d))))
      (let [{:syms [a/b c/d]} {'a/b 1 'c/d 2}]
        (testing ":syms"
          (is (= 1 b))
          (is (= 2 d))))
      (let [{:keys [::s/x ::s/y]} {:clojure.string/x 1 :clojure.string/y 2}]
        (testing ":keys"
          (is (= x 1))
          (is (= y 2))))
      )))

(deftest keywords-in-destructuring
  (let [m {:a 1 :b 2}]
    (let [{:keys [:a :b]} m]
      (is (= [1 2] [a b])))
    (let [{:keys [:a :b :c] :or {c 3}} m]
      (is (= [1 2 3] [a b c])))))

(deftest namespaced-keywords-in-destructuring
  (let [m {:a/b 1 :c/d 2}]
    (let [{:keys [:a/b :c/d]} m]
      (is (= [1 2] [b d])))
    (let [{:keys [:a/b :c/d :e/f] :or {f 3}} m]
      (is (= [1 2 3] [b d f])))))

(deftest namespaced-keys-in-destructuring
  (let [m {:a/b 1 :c/d 2}]
    (let [{:keys [a/b c/d]} m]
      (is (= [1 2] [b d])))
    (let [{:keys [a/b c/d e/f] :or {f 3}} m]
      (is (= [1 2 3] [b d f])))))

(deftest namespaced-syms-in-destructuring
  (let [{:syms [a/b c/d e/f] :or {f 3}} {'a/b 1 'c/d 2}]
    (is (= [1 2 3] [b d f]))))

(deftest namespaced-keys-syntax
  (let [{:a/keys [b c d] :or {d 3}} {:a/b 1 :a/c 2}]
    (is (= [1 2 3] [b c d]))))

(deftest namespaced-syms-syntax
  (let [{:a/syms [b c d] :or {d 3}} {'a/b 1 'a/c 2}]
    (is (= [1 2 3] [b c d]))))

(deftest resolve-keyword-ns-alias-in-destructuring
  (let [{:keys [::s/x ::s/y ::s/z] :or {z 3}} {:clojure.string/x 1 :clojure.string/y 2}]
    (is (= [1 2 3] [x y z]))))

(defprotocol IHasFirst
  (-get-first [this]))

(defprotocol IFindsFirst
  (-find-first [this other]))

(deftype First [xs]
  ISeqable
  (-seq [this] (seq xs))
  IIndexed
  (-nth [this i] (nth xs i))
  (-nth [this i not-found] (nth xs i not-found))
  IFn
  (-invoke [[x]] x)
  (-invoke [this x] this)
  Object
  (toString [[x]] (str x))
  IHasFirst
  (-get-first [[x]] x)
  IFindsFirst
  (-find-first [_ [x]] x))

(deftype DestructuringWithLocals [a]
  IFindsFirst
  (-find-first [_ [x y]]
    [x y a]))

(deftest test-protocol-method-destructuring
  (testing "Testing protocol method destructuring"
    (let [fv (First. [1 2 3])
          fs (First. "asdf")]
      (testing "basic operations"
        (is (= (fv) 1))
        (is (= (fs) \a))
        (is (= (str fs) \a))
        (is (= (-get-first fv) 1))
        (is (= (-get-first fs) \a))
        (is (= (-find-first fv [1]) 1))
        (is (identical? (fv 1) fv))))
    (let [t (DestructuringWithLocals. 1)]
      (testing "with locals"
        (is (= [2 3 1] (-find-first t [2 3])))))))

(defn destructure-1216
  ([kvs] kvs)
  ([k v & args] [k v args]))

(defn foo-1216
  ([a] (foo-1216 a 10))
  ([a b & [c]] [a b c]))

(deftest test-cljs-1216
  (testing "varargs regression"
    (is (= (foo-1216 1) [1 10 nil]))
    (is (= (foo-1216 1 2) [1 2 nil]))
    (is (= (foo-1216 1 2 3) [1 2 3]))
    (is (= [1 2 [3 4]]
          (destructure-1216 1 2 3 4)))
    (is (= [1 2 [3 4]]
          (apply destructure-1216 [1 2 3 4])))
    (is (= (destructure-1216 1 2 3 4)[1 2 [3 4]]
          (apply destructure-1216 [1 2 3 4])))))

(defprotocol CLJS-1600-IFoo
  (foo-fn [_ {:keys [a b] :as x}]))

(defrecord CLJS-1600-Foo []
  CLJS-1600-IFoo
  (foo-fn [_ {:keys [a b] :as args}]
    args))

(deftest test-cljs-1600
  (let [foo (reify
              CLJS-1600-IFoo
              (foo-fn [_ {:keys [a b] :as args}]
                args))]
    (is (= (foo-fn (->CLJS-1600-Foo) {:a 1 :b 2})
          {:a 1 :b 2}))
    (is (= (foo-fn foo {:a 1 :b 2})
          {:a 1 :b 2})))
  ;; test that the destructuring works
  (let [foo (reify
              CLJS-1600-IFoo
              (foo-fn [_ {:keys [a b] :as args}]
                {:a a :b b}))]
    (is (= (foo-fn foo {:a 1 :b 2})
          {:a 1 :b 2})))
  (let [foo (reify
              CLJS-1600-IFoo
              (foo-fn [_ {:keys [a b c] :or {c 3}}]
                {:c c}))]
    (is (= (foo-fn foo {:a 1 :b 2})
          {:c 3}))))

(deftest test-cljs-3076
  (let [f (fn [& [a _]]
            a)]
    (is (nil? (f nil)))
    (is (= 1 (f 1)))
    (is (= 1 (f 1 2))))
  (let []))

(deftest test-pam-dupes?
  (is (false? (#'pam-dupes? #js [:a 1 :b 2 :c 3])))
  (is (true? (#'pam-dupes? #js [:a 1 :b 2 :a 3]))))

(deftest test-pam-new-size
  (is (== 6 (#'pam-new-size #js [:a 1 :b 2 :c 3])))
  (is (== 4 (#'pam-new-size #js [:a 1 :b 2 :a 3]))))

(deftest singleton-map-in-destructure-context
  (let [sample-map {:a 1 :b 2}
        {:keys [a] :as m1} (list sample-map)]
    (is (= m1 sample-map))
    (is (= a 1))))

(deftest trailing-map-destructuring
  (let [add  (fn [& {:keys [a b]}] (+ a b))
        addn (fn [n & {:keys [a b]}] (+ n a b))]
    (testing "that kwargs are applied properly given a map in place of the key/val pairs"
      (is (= 3 (add  :a 1 :b 2)))
      (is (= 3 (add  {:a 1 :b 2})))
      (is (= 13 (addn 10 :a 1 :b 2)))
      (is (= 13 (addn 10 {:a 1 :b 2})))
      (is (= 103 ((partial addn 100) :a 1 {:b 2})))
      (is (= 103 ((partial addn 100 :a 1) {:b 2})))
      (is (= 107 ((partial addn 100 :a 1) {:a 5 :b 2}))))
    (testing "built maps"
      (let [{:as m1} (list :a 1 :b 2)
            {:as m2} (list :a 1 :b 2 {:c 3})
            {:as m3} (list :a 1 :b 2 {:a 0})
            {:keys [a4] :as m4} (list nil)]
        (= m1 {:a 1 :b 2})
        (= m2 {:a 1 :b 2 :c 3})
        (= m3 {:a 0 :b 2})
        (= m1 (seq-to-map-for-destructuring (list :a 1 :b 2)))
        (= m2 (seq-to-map-for-destructuring (list :a 1 :b 2 {:c 3})))
        (= m3 (seq-to-map-for-destructuring (list :a 1 :b 2 {:a 0})))
        (= a4 nil)))))

(deftest keys-bang
  (let [sample-map {:a 1 :b 2}]
    (testing ":keys! happy path, binds and throws when key missing"
      (is (= 1 (let [{:keys! [a b]} sample-map] a)))
      (is (thrown? Error (let [{:keys! [a b]} {:a 1}] a))))
    (testing ":keys! with & bind and don't bind"
      (is (= 1 (let [{:keys! [a & :b]} sample-map] a)))
      (is (thrown? Error (let [{:keys! [a & :b]} {:a 1}] a))))
    (testing "nested maps with :keys! &"
      (let [sample-map {:a 1 :b {:a 2 :b 3 :c 4 :d 42}}
            {a :a {aa :a :as m :keys! [b c & :d]} :b} sample-map]
        (is (= m (:b sample-map)))
        (is (= a 1))
        (is (= aa 2))
        (is (= b 3))
        (is (= c 4))
        (is (thrown? Error (let [{a :a {aa :a :as m :keys! [b c & :d :e]} :b} sample-map] a)))
        (is (thrown? Error (let [{a :a {aa :a :as m :keys! [b c & :d]} :b} (update sample-map :b dissoc :c)] a)))))
    (testing "a broad range of qualified names/declarators with :keys! &"
      (let [sample-map {:foo/a 1 :b 2 :foo/c 3}
            {:keys! [foo/a & :b]} sample-map
            {:keys! [b & :foo/c]} sample-map
            sample-map2 {:foo/aa 1 :bb 2 :foo/cc 3}
            {:foo/keys! [aa & :foo/cc]} sample-map2]
        (is (= a 1))
        (is (= b 2))
        (is (thrown? Error (let [{:keys! [b & :foo/c]} (dissoc sample-map :b)] b)))
        (is (thrown? Error (let [{:keys! [b & :foo/c]} (dissoc sample-map :foo/c)] b)))
        (is (= 1 (let [{:foo/keys! [aa & :bb]} (assoc sample-map2 :foo/bb 42)] aa)))
        (is (= aa 1))
        (is (= 1 (let [{:keys! [::a & ::b]} {::a 1 , ::b 2}] a)))))))

(deftest syms-bang
  (let [sample-map '{a 1 b 2}]
    (testing ":syms! happy path, binds and throws when key missing"
      (is (= 1 (let [{:syms! [a b]} sample-map] a)))
      (is (thrown? Error (let [{:syms! [a b]} {:a 1}] a))))
    (testing ":syms! with & bind and don't bind"
      (is (= 1 (let [{:syms! [a & 'b]} sample-map] a)))
      (is (thrown? Error (let [{:syms! [a & 'b]} {:a 1}] a))))
    (testing "nested maps with :syms! &"
      (let [sample-map '{a 1 b {a 2 b 3 c 4 d 42}}
            {a 'a {aa 'a :as m :syms! [b c & 'd]} 'b} sample-map]
        (is (= m ('b sample-map)))
        (is (= a 1))
        (is (= aa 2))
        (is (= b 3))
        (is (= c 4))
        (is (thrown? Error (let [{a 'a {aa :a :as m :syms! [b c & 'd 'e]} 'b} sample-map] a)))
        (is (thrown? Error (let [{a 'a {aa :a :as m :syms! [b c & 'd]} 'b} (update sample-map 'b dissoc 'c)] a)))))
    (testing "a broad range of qualified names/declarators with :syms! &"
      (let [sample-map '{foo/a 1 b 2 foo/c 3}
            {:syms! [foo/a & 'b]} sample-map
            {:syms! [b & 'foo/c]} sample-map
            sample-map2 '{foo/aa 1 bb 2 foo/cc 3}
            {:foo/syms! [aa & 'foo/cc]} sample-map2]
        (is (= a 1))
        (is (= b 2))
        (is (thrown? Error (let [{:syms! [b & 'foo/c]} (dissoc sample-map 'b)] b)))
        (is (thrown? Error (let [{:syms! [b & 'foo/c]} (dissoc sample-map 'foo/c)] b)))
        (is (= aa 1))
        (is (= 1 (let [{:foo/syms! [aa & 'bb]} sample-map2] aa)))))))

(deftest strs-bang
  (let [sample-map {"a" 1 "b" 2}]
    (testing ":strs! happy path, binds and throws when key missing"
      (is (= 1 (let [{:strs! [a b]} sample-map] a)))
      (is (thrown? Error (let [{:strs! [a b]} {:a 1}] a))))
    (testing ":strs! with & bind and don't bind"
      (is (= 1 (let [{:strs! [a & "b"]} sample-map] a)))
      (is (thrown? Error (let [{:strs! [a & "b"]} {:a 1}] a))))
    (testing "nested maps with :strs! &"
      (let [sample-map {"a" 1 "b" {"a" 2 "b" 3 "c" 4 "d" 42}}
            {a "a" {aa "a" :as m :strs! [b c & "d"]} "b"} sample-map]
        (is (= m (get sample-map "b")))
        (is (= a 1))
        (is (= aa 2))
        (is (= b 3))
        (is (= c 4))
        (is (thrown? Error (let [{a "a" {aa "a" :as m :strs! [b c & "d" "e"]} "b"} sample-map] a)))
        (is (thrown? Error (let [{a "a" {aa "a" :as m :strs! [b c & "d"]} "b"} (update sample-map "b" dissoc "c")] a)))))))

(deftest select-directive
  (let [m {:a 1 :b 2 :c 3 :d 4
           'sa 10 'sb 20 'sc 30 'sd 40
           "stra" 100 "strb" 200 "strc" 300 "strd" 400
           :foo/x 1000 :foo/y 2000 :foo/z 3000
           ::x 10000 ::y 20000 ::z 30000
           :nested {:aa 1 'saa 10 "straa" 100}}

        {:keys [a b & :c :z]
         :keys! [d]
         :select keys-sel} m

        {:syms [sa sb & 'sc 'sz]
         :syms! [sd]
         :select syms-sel} m

        {:strs [stra strb & "strc" "strz"]
         :strs! [strd]
         :select strs-sel} m

        {:foo/keys [x & :y :zz]
         :foo/keys! [z]
         :select qkeys-sel} m

        {::keys [x & :y :zz]
         ::keys! [z]
         :select aqkeys-sel} m

        {{aa :aa saa 'saa
          :select nest-sel} :nested
         aqx ::x
         :select tl-sel} m

        {:keys! [a b & :c]
         :keys [d & :z]
         :or {}
         :select or-sel} m

        {:keys [a b c d]
         :syms [sa sb sc sd]
         :strs [stra strb strc strd]
         :foo/keys! [x y z]
         ::keys [x y z]
         nest :nested
         :as mm
         :select sel-mm} m]
    (are [expected result] (= expected result)
      keys-sel {:a 1 :b 2 :c 3 :d 4}
      syms-sel '{sa 10 sb 20 sc 30 sd 40}
      strs-sel {"stra" 100 "strb" 200 "strc" 300 "strd" 400}
      qkeys-sel #:foo{:x 1000 :y 2000 :z 3000}
      aqkeys-sel #::{:x 10000 :y 20000 :z 30000}
      nest-sel '{:aa 1, saa 10}
      tl-sel '{:nested {:aa 1, saa 10} ::x 10000}
      or-sel {:a 1 :b 2 :c 3 :d 4}
      sel-mm mm))
  (testing "base cases"
    (is (nil? (let [{{a :a} :n :select s} nil] s))
        "if you haven't supplied a map, select won't make one for no reason")

    (testing "you get what you supplied if nothing else"
      (is (= {} (let [{{a :a} :n :select s} {}] s)))
      (is (= {:n nil} (let [{{a :a} :n :select s} {:n nil}] s)))
      (is (= {:n {}} (let [{{a :a} :n :select s} {:n {}}] s))))

    (testing ":or defaults can turn nothing into something"
      (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :select s} nil] s)))
      (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :select s} {:n nil}] s))))))

(deftest select-or
  (let [sample-map {:a 1, :b 2, :c  {:aa 10 :bb 20},
                    'd 4  'e 5  'f  {'dd 40 'ee 50},
                    "g" 6 "h" 7 "i" {"gg" 60 "hh" 70},}]
    (testing "happy path"
      (testing ":keys + :select + :or"
        (let [{:keys [a b z & :c :d] {:keys! [aa & :bb]} :c
               :or {:d 42, z :or-z}
               :select m
               :excess excess
               :all all} sample-map]
          (is (= 1 a))
          (is (= 2 b))
          (is (= 10 aa))
          (is (= {:z :or-z, :c {:aa 10, :bb 20}, :b 2, :d 42, :a 1} m))
          (is (= all (merge-deep excess all)))))

      (testing ":syms + :select + :or"
        (let [{:syms [d e z & 'd 'f] {:syms! [dd & 'ee]} 'f
               :or {'d 42, z :or-z}
               :select m
               :excess excess
               :all all
               :defaults dfs} sample-map]
          (is (= 4 d))
          (is (= 5 e))
          (is (= 40 dd))
          (is (= '{f {dd 40, ee 50}, e 5, d 4, z :or-z} m))
          (is (= all (merge-deep excess all)))))

      (testing ":strs + :select + :or"
        (let [{:strs [g h z & "d" "i"] {:strs! [gg & "hh"]} "i"
               :or {"d" 42, z :or-z}
               :select m
               :excess excess
               :all all} sample-map]
          (is (= 6 g))
          (is (= 7 h))
          (is (= 60 gg))
          (is (= {"d" 42, "z" :or-z, "i" {"gg" 60, "hh" 70}, "g" 6, "h" 7} m))
          (is (= all (merge-deep excess all)))))

      (testing "mixed things after &"
        (is (= 1 (let [{:keys [a & 'b]} {:a 1}] a)))
        (is (= 1 (let [{:keys! [a & 'b "c"]} {:a 1, 'b 2, "c" 3}] a)))))))

(deftest all-directive
  (testing "base cases"
    (testing "you get what you supplied if nothing else"
      (is (= {:a 1 :b 2 :c 3}
             (let [{:keys [a] :all m} {:a 1 :b 2 :c 3}] m)))
      (is (nil? (let [{:keys [a] :all m} nil] m)))
      (is (= {} (let [{:keys [a] :all m} {}] m)))
      (is (nil? (let [{{a :a} :n :all m} nil] m)))
      (is (= {} (let [{{a :a} :n :all m} {}] m)))
      (is (= {:n nil} (let [{{a :a} :n :all m} {:n nil}] m)))
      (is (= {:n {}} (let [{{a :a} :n :all m} {:n {}}] m)))
      (testing "with binding names"
        (is (= {:a 42} (let [{a :a :or {a 42} :all m} {}] m)))
        (is (= {:a 1 :b 2} (let [{a :a :or {a 42} :all m} {:a 1 :b 2}] m)))))
    (testing "empty :or"
      (is (nil? (let [{:keys [a] :or {} :all m} nil] m)))
      (is (= {} (let [{:keys [a] :or {} :all m} {}] m)))
      (is (= {:n {}} (let [{{a :a :or {}} :n :or {} :all m} {:n {}}] m))))
    (testing "all turns nothing into something"
      (is (= {:a 42} (let [{:keys [a] :or {a 42} :all m} nil] m)))
      (is (= {:a 42} (let [{:keys [a] :or {a 42} :all m} {}] m)))
      (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :all m} {:n nil}] m)))))
  (testing ":or defaults applied in :all"
    (is (= {:a 1}       (let [{:keys [a] :or {a 42} :all m} {:a 1}] m)))
    (is (= {:n {:a 42}} (let [{{a :a :or {a 42}} :n :all m} nil] m)))
    (is (= {:n {:nn {:a 1 :b 2}}}
           (let [{{{a :a :or {a 1}} :nn :or {}} :n :or {} :all m} {:n {:nn {:b 2}}}] m)))
    (is (= [{:n1 {:a 1}, :n2 {:b 20, :c 30}} {:a 1} {:b 20 :c 30}]
           (let [{{a :a :or {a 1} :all all-n1} :n1
                  {b :b :or {b 2} :all all-n2} :n2
                  :all outer-all}
                 {:n1 {} :n2 {:b 20 :c 30}}]
             [outer-all all-n1 all-n2]))))
  (testing "paired with &"
    (is (= {:z 42 :a 1 :b 2}
           (let [{:keys [a b & :c :z] :or {:z 42} :all m} {:a 1 :b 2}] m)))
    (is (= {:z 100 :a 1 :b 2}
           (let [{:keys [a b & :c :z] :or {:z 42} :all m} {:a 1 :b 2 :z 100}] m))))
  (testing "combinations"
    (let [sample-map {:a 1, :b 2, :c {:aa 10},
                      'd 4, 'e 5, 'f {'dd 40},
                      "g" 6, "h" 7, "i" {"gg" 60},
                      :foo/x 1000, :foo/y 2000,
                      ::z 3000,
                      :extra 42}
          {:keys [a & :missing]
           :keys! [b]
           {:keys [aa & :bb] :or {:bb 200} :all all-c} :c
           :syms [d]
           :syms! [e]
           {:syms [dd & 'ee] :or {'ee 500} :all all-f} 'f
           :strs [g]
           :strs! [h]
           {:strs [gg & "hh"] :or {"hh" 700} :all all-i} "i"
           :foo/keys [x]
           ::keys [z]
           :or {:missing :default-missing}
           :all all-m
           :select sel-m
           :excess excess-m
           :as as-m} sample-map]

      (is (= 1 a)) (is (= 2 b))
      (is (= 4 d)) (is (= 5 e))
      (is (= 6 g)) (is (= 7 h))
      (is (= 1000 x)) (is (= 3000 z))
      (is (= {:aa 10 :bb 200} all-c))
      (is (= '{dd 40 ee 500} all-f))
      (is (= {"gg" 60 "hh" 700} all-i))
      (is (= as-m sample-map))
      (is (= all-m (merge-deep sel-m excess-m)))

      (testing ":all merges manually"
        (is (= all-m (merge sample-map
                            {:missing :default-missing
                             :c all-c
                             'f all-f
                             "i" all-i})))
        (is (contains? all-m :extra))
        (is (contains? all-m :foo/y))
        (is (= sel-m (dissoc all-m :extra :foo/y)))))))

(deftest excess
  (let [sample-map {:a 1, :b 2, :c  {:aa 10},
                    'd 4  'e 5  'f  {'dd 40 'ee 50},
                    "g" 6 "h" 7 "i" {"gg" 60 "hh" 70}}]
    (testing "happy path"
      (let [{:keys [a] :excess exa} (select-keys sample-map [:a :b :c])
            {:keys [a b c] :excess exnil} (select-keys sample-map [:a :b :c])
            {{:excess exnest} :c} sample-map
            {:keys [a c] :excess exkws} (select-keys sample-map [:a :b :c])
            {:syms [d f] :excess exsyms} (select-keys sample-map '[d e f])
            {:strs [g i] :excess exstrs} (select-keys sample-map ["g" "h" "i"])]
        (is (= {:b 2 :c {:aa 10}} exa))
        (is (= {:aa 10} exnest))
        (is (= {:b 2} exkws))
        (is (= '{e 5} exsyms))
        (is (= {"h" 7} exstrs))

        (testing ":excess predicative use"
          (is (nil? exnil))
          (is (nil? (let [{:excess ex} {}] ex)))
          (is (nil? (let [{:keys [a] :excess ex} nil] ex)))

          (let [{:keys [a] :excess ex-some} (select-keys sample-map [:a :b :c])
                {:keys [a b c] :excess ex-none} (assoc (select-keys sample-map [:a :b :c]) :b nil)]
            (is (some-vals ex-some))
            (is (not (some-vals ex-none)))))))

    (testing ":excess retains nil values"
      (let [{:keys [a] :excess ex-nil1} (assoc (select-keys sample-map [:a :b :c]) :b nil)
            {{:keys [aa] :excess ex-nil2} :c} (assoc-in sample-map [:c :bb] nil)]
        (is (= {:b nil :c {:aa 10}} ex-nil1))
        (is (= {:bb nil} ex-nil2))))

    (testing ":excess and :or to ensure that defaults do not show up"
      (let [{:keys [a z] :or {z 99} :excess exor} (select-keys sample-map [:a :b :c])]
        (is (= {:b 2 :c {:aa 10}} exor))))

    (testing "nested :excess, also with &"
      (let [{:keys [a] {:keys [aa] :excess exc} :c} sample-map
            {:keys! [a & :b :c]
             :syms! [& 'd 'e 'f]
             :strs! [&  "g" "h" "i"]
             {:keys [zz] :or {:zz 999} :excess exinner1} :c
             {:syms [yy] :or {'yy 999} :excess exinner2} 'f
             {:strs [xx] :or {"xx" 999} :excess exinner3} "i"
             :excess exouter} sample-map]
        (is (nil? exc))
        (is (= {:aa 10} exinner1))
        (is (= {'dd 40 'ee 50} exinner2))
        (is (= {"gg" 60 "hh" 70} exinner3))
        (is (= '{:c {:aa 10}, f {dd 40, ee 50}, "i" {"gg" 60, "hh" 70}} exouter))))

    (testing ":excess with namespace-qualification"
      (let [nsmap {:foo/x 1000, :foo/y 2000, ::z 3000}
            {:foo/keys [x] :excess exfoo} nsmap
            {::keys [z] :excess exauto} nsmap
            {:foo/keys [x] ::keys [z] :excess exmix} nsmap
            {:foo/keys [x y] ::keys [z] :excess exall} nsmap]
        (is (= {:foo/y 2000 ::z 3000} exfoo))
        (is (= {:foo/x 1000 :foo/y 2000} exauto))
        (is (= {:foo/y 2000} exmix))
        (is (nil? exall))))))

(deftest req!-directive
  (let [kw-map {:long-a 1 :b 2 :nested {:c 3}}
        sym-map '{long-a 1 b 2 nested {c 3}}
        str-map {"long-a" 1 "b" 2 "nested" {"c" 3}}]
    (testing "name/key binding form in :req!"
      (is (= 1 (let [{:req! {a :long-a}} kw-map] a)))
      (is (= 1 (let [{:req! {a 'long-a}} sym-map] a)))
      (is (= 1 (let [{:req! {a "long-a"}} str-map] a)))

      (is (thrown? Error (let [{:req! {a :long-a}} {}] a)))
      (is (thrown? Error (let [{:req! {a 'long-a}} {}] a)))
      (is (thrown? Error (let [{:req! {a "long-a"}} {}] a))))

    (testing "destructure-form/key form in :req!"
      (is (= 3 (let [{:req! {{:keys! [c]} :nested}} kw-map] c)))
      (is (= 3 (let [{:req! {{:syms! [c]} 'nested}} sym-map] c)))
      (is (= 3 (let [{:req! {{:strs! [c]} "nested"}} str-map] c)))

      (is (thrown? Error (let [{:req! {{:keys! [c]} :nested}} {}] c)))
      (is (thrown? Error (let [{:req! {{:syms! [c]} 'nested}} {}] c)))
      (is (thrown? Error (let [{:req! {{:strs! [c]} "nested"}} {}] c))))

    (testing "mixing :req! with checked and optional keys "
      (is (= [1 2 nil] (let [{:keys! [b], :keys [d], :req! {a :long-a}} kw-map] [a b d])))
      (is (= [1 2 nil] (let [{:syms! [b], :syms [d], :req! {a 'long-a}} sym-map] [a b d])))
      (is (= [1 2 nil] (let [{:strs! [b], :strs [d], :req! {a "long-a"}} str-map] [a b d]))))

    (testing ":req! with :or"
      (is (= [1 2 42] (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}} kw-map] [a b d])))
      (is (= [1 2 42] (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}} sym-map] [a b d])))
      (is (= [1 2 42] (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}} str-map] [a b d])))
      )

    (testing ":req! with :missing collects"
      (is (= {:long-a nil} (let [{:req! {a :long-a}, :missing miss} {}] miss)))
      (is (= '{long-a nil} (let [{:req! {a 'long-a}, :missing miss} {}] miss)))
      (is (= {"long-a" nil} (let [{:req! {a "long-a"}, :missing miss} {}] miss)))

      (is (= {:nested {:c nil}} (let [{:req! {{:keys! [c]} :nested}, :missing miss} {}] miss)))
      (is (= '{nested {c nil}} (let [{:req! {{:syms! [c]} 'nested}, :missing miss} {}] miss)))
      (is (= {"nested" {"c" nil}} (let [{:req! {{:strs! [c]} "nested"}, :missing miss} {}] miss))))

    (testing ":req! with :select"
      (is (= {:long-a 1, :b 2, :d 42}
             (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}, :select sel} kw-map] sel)))
      (is (= '{b 2, long-a 1, d 42}
             (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}, :select sel} sym-map] sel)))
      (is (= {"d" 42, "long-a" 1, "b" 2}
             (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}, :select sel} str-map] sel))))

    (testing ":req! with :excess"
      (is (= {:nested {:c 3}}
             (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}, :excess exc} kw-map] exc)))
      (is (= '{nested {c 3}}
             (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}, :excess exc} sym-map] exc)))
      (is (= {"nested" {"c" 3}}
             (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}, :excess exc} str-map] exc))))

    (testing ":req! with :all"
      (is (= {:d 42, :long-a 1, :b 2, :nested {:c 3}}
             (let [{:keys! [b], :keys [d], :req! {a :long-a}, :or {d 42}, :all all} kw-map] all)))
      (is (= '{d 42, long-a 1, b 2, nested {c 3}}
             (let [{:syms! [b], :syms [d], :req! {a 'long-a}, :or {d 42}, :all all} sym-map] all)))
      (is (= {"d" 42, "long-a" 1, "b" 2, "nested" {"c" 3}}
             (let [{:strs! [b], :strs [d], :req! {a "long-a"}, :or {d 42}, :all all} str-map] all))))))

(deftest missing-directive
  (let [keys-map {:a 1 :b 2 :nest {:aa 10}}
        {:keys! [a b], :missing mkeys-nil} keys-map
        {:keys! [a b c], :missing mkeys-c} keys-map
        {:keys! [a b & :c], :missing mkeys-c&} keys-map
      
        syms-map '{a 1 b 2 nest {aa 10}}
        {:syms! [a b], :missing msyms-nil} syms-map
        {:syms! [a b c], :missing msyms-c} syms-map
        {:syms! [a b & 'c], :missing msyms-c&} syms-map

        strs-map {"a" 1 "b" 2 "nest" {"aa" 10}}
        {:strs! [a b], :missing mstrs-nil} strs-map
        {:strs! [a b c], :missing mstrs-c} strs-map
        {:strs! [a b & "c"], :missing mstrs-c&} strs-map

        q-map {:foo/a 1 :b 2 :foo/c 3 ::d 4}
        {:keys! [foo/a :foo/c] :missing mq-nil} q-map
        {:keys! [b & :foo/d] :missing mq-d} q-map
        {:keys! [foo/a & :foo/d] :missing mq-d&} q-map
        {:foo/keys! [a c] :missing q-nil} q-map
        {:foo/keys! [a & :foo/d] :missing q-d} q-map
        {:foo/keys! [a & :foo/d] :missing q-d&} q-map
        {::keys! [d] :missing aq-nil} q-map]

    (testing "1-level :missing keys for keys/qkeys/syms/strs"
      (is (nil? mkeys-nil))
      (is (= mkeys-c {:c nil}))
      (is (= mkeys-c& {:c nil}))

      (is (nil? msyms-nil))
      (is (= msyms-c '{c nil}))
      (is (= msyms-c& '{c nil}))

      (is (nil? mstrs-nil))
      (is (= mstrs-c {"c" nil}))
      (is (= mstrs-c& {"c" nil}))
      
      (is (nil? mq-nil))
      (is (= mq-d #:foo{:d nil}))
      (is (= mq-d& #:foo{:d nil}))
      (is (nil? q-nil))
      (is (= q-d #:foo{:d nil}))
      (is (= q-d& #:foo{:d nil}))
      (is (nil? aq-nil)))

    (testing "required nested map that also has required keys, covering the following cases:
               - :nest is missing
               - :nest is nil
               - :nest is a map missing :x and/or :y
               - :nest is a map having everything that's required"
      (let [sample-nest {:a 0 :b 0}]
        (are [input-map expected] (= expected
                                     (let [{:keys! [a b & :nest]
                                            {:keys! [x y]} :nest
                                            :missing mkeys-missing}
                                           input-map]
                                       mkeys-missing))

          sample-nest {:nest {:x nil, :y nil}}
          
          (assoc sample-nest :nest nil) {:nest {:x nil, :y nil}}
          
          (assoc sample-nest :nest {:x 1}) {:nest {:y nil}}

          (assoc sample-nest :nest {:x 1 :y 2}) nil)))

    (testing "that a nested map required keys is captured with the outer :missing"
      (let [{:keys! [a b], {:keys! [bb]} :nest :missing mkeys-outer} keys-map]
        (is (= mkeys-outer {:nest {:bb nil}}))))))

(deftest selector-test
  (let [sample-map {:a 1 :b 2 :c 3 :d 4
                    :e 5
                    ::x 10000
                    :nested {:aa 1 'saa 10}}]
    ;; compile time
    #_(testing "error cases"
      (is (thrown? Exception (eval '(selector {:keys [a b]}))))
      (is (thrown? Exception (eval '(selector sample-map))))
      (is (thrown? Exception (eval '(selector nil))))
      (is (thrown? Exception (eval '(selector {})))))

    (testing "single directives return their values directly"
      (let [ex1 (selector {:keys [a b & :c :z]
                           :keys! [d]
                           :select keys-sel})]
        (is (= {:a 1 :b 2 :c 3 :d 4}
               (ex1 sample-map)))

        (testing "checked keys without :missing should throw"
          (is (thrown? Error (ex1 (dissoc sample-map :d)))))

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

    (testing ":select plus :missing"
      (testing "but nothing missing"
        (let [ex2 (selector {:keys [a b & :c :z]
                             :keys! [d]
                             :select keys-sel
                             :missing keys-missing})]
          (is (= {:select {:a 1 :b 2 :c 3 :d 4}}
                 (ex2 sample-map)))))

      (testing "nested with :missing regression"
        (let [f (selector {:req! {{:as c} :card}
                           :missing m})]
          (are [m exp] (= exp (f m))
            {}  {:card nil}
            nil {:card nil}
            {:card {}} nil
            {:card {:n 42}} nil))))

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
               (exnest sample-map))))

      (testing "nested with :select regression"
        (let [f (selector {:req! {{:keys [a]} :card}
                           :missing m
                           :select  s})]
          (are [m exp] (= exp (f m))
            {}  {:missing {:card nil} :select {}}
            nil {:missing {:card nil}}
            {:card {}} {:select {:card {}}}
            {:card {:n 42}} {:select {:card {}}}
            {:card {:a 42}} {:select {:card {:a 42}}}))

        (let [f! (selector {:req! {{:keys! [a]} :card}
                            :missing m
                            :select  s})]
          (are [m exp] (= exp (f! m))
            {} {:missing {:card {:a nil}} :select {}}
            nil {:missing {:card {:a nil}}}
            {:card {}} {:missing {:card {:a nil}} :select {:card {}}}
            {:card {:n 42}} {:missing {:card {:a nil}} :select {:card {}}}
            {:card {:a 42}} {:select {:card {:a 42}}}))))

    (testing "nested selection behavior with _ bindings"
      (let [exnest_ (selector {{aa :aa saa 'saa
                                :select _} :nested
                               aqx ::x
                               :select _})]
        (is (= {::x 10000 :nested {:aa 1 'saa 10}}
               (exnest_ sample-map)))))

    (testing ":req! selector"
      (let [req!sel (selector {:keys! [a b],
                               :keys [d z & :c],
                               :req! {x ::x, {:keys [aa]} :nested},
                               :or {z 42},
                               :select sel
                               :excess exc})]
        (is (= {:select {:nested {:aa 1}, :z 42, ::x 10000, :c 3, :b 2, :d 4, :a 1},
                :excess {:e 5, :nested '{saa 10}}}
               (req!sel sample-map)))))))

(comment

  (cljs.test/run-tests)

  )
