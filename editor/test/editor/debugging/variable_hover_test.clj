;; Copyright 2020-2026 The Defold Foundation
;; Copyright 2014-2020 King
;; Copyright 2009-2014 Ragnar Svensson, Christian Murray
;; Licensed under the Defold License version 1.0 (the "License"); you may not use
;; this file except in compliance with the License.
;;
;; You may obtain a copy of the License, together with FAQs at
;; https://www.defold.com/license
;;
;; Unless required by applicable law or agreed to in writing, software distributed
;; under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR
;; CONDITIONS OF ANY KIND, either express or implied. See the License for the
;; specific language governing permissions and limitations under the License.

(ns editor.debugging.variable-hover-test
  (:require [clojure.test :refer :all]
            [editor.code.data :as data :refer [->Cursor]]
            [editor.debugging.dap :as dap]
            [editor.debugging.variable-hover :as variable-hover]
            [editor.debugging.variable-tree :as variable-tree]
            [support.dap-util :as dap-util]
            [util.coll :as coll]))

(set! *warn-on-reflection* true)

(def ^:private proj-path "/main/player.script")

;; Hover results by expression, in the shape the engine adapter's hover
;; context returns. Expressions absent from the map are rejected the way the
;; adapter rejects calls and other unsupported input.
(def ^:private hover-results
  {"health" {:result "100" :type "number" :variablesReference 0}
   "nil_var" {:result "nil" :type "nil" :variablesReference 0}
   "self" {:result "table: 0x01" :type "table" :variablesReference 1}
   "self.weapon_popup.scale_default" {:result "1" :type "number" :variablesReference 0}
   "empty" {:result "table: 0x03" :type "table" :variablesReference 3}})

;; Watch results by expression, for expressions the hover context rejects but
;; Lua evaluation resolves, such as fields of userdata.
(def ^:private watch-results
  {"self.pos.x" {:result "12.5" :type "number" :variablesReference 0}})

(def ^:private children
  {1 [{:name "weapon_popup" :value "table: 0x02" :variablesReference 2}
      {:name "speed" :value "4.5" :variablesReference 0}]
   2 [{:name "scale_default" :value "1" :variablesReference 0}]
   3 []})

(defn- fake-adapter [{:keys [command arguments] :as request} _ out _]
  (case command
    "threads" (dap-util/respond! out request {:threads [{:id 7 :name "Lua"}]})
    "pause" (do (dap-util/respond! out request {})
                (dap-util/event! out "stopped" {:threadId 7}))
    "continue" (do (dap-util/respond! out request {})
                   (dap-util/event! out "continued" {:threadId 7}))
    "evaluate" (if-some [result (get (if (= "watch" (:context arguments)) watch-results hover-results)
                                     (:expression arguments))]
                 (dap-util/respond! out request result)
                 (dap-util/reject! out request "Expression does not evaluate"))
    "variables" (dap-util/respond! out request {:variables (get children (:variablesReference arguments))})))

(defmacro ^:private with-suspension
  "Run the body with a fake adapter suspended at frame 42 of proj-path.

  Binds session, events, requests and suspension-frame."
  [& body]
  `(dap-util/with-adapter
     "/project"
     {}
     fake-adapter
     (dap/control! ~'session "pause")
     (let [[event# snapshot#] (dap-util/take-event! ~'events)
           ~'suspension-frame {:file proj-path
                               :frame-id 42
                               :debug-session ~'session
                               :snapshot snapshot#}]
       (is (= :stopped event#))
       ~@body)))

(defn- region-at [suspension-frame file line col]
  (variable-hover/variable-hover-region suspension-frame file (data/identifier-expression-at-cursor [line] (->Cursor 0 col))))

(defn- evaluate-requests [requests]
  (filterv #(= "evaluate" (:command %)) @requests))

;; -----------------------------------------------------------------------------
;; render-value, expandable?
;; -----------------------------------------------------------------------------

(deftest render-value-test
  (is (= "health = 100" (variable-hover/render-value "health" "100")))
  (is (= "name = \"hi\"" (variable-hover/render-value "name" "\"hi\"")))
  (is (= "x = nil" (variable-hover/render-value "x" "nil"))))

(deftest expandable-test
  (is (true? (variable-hover/expandable? {:variablesReference 5})))
  (is (false? (variable-hover/expandable? {:variablesReference 0})))
  (is (false? (variable-hover/expandable? {}))))

;; -----------------------------------------------------------------------------
;; truncate-hover-text
;; -----------------------------------------------------------------------------

(deftest truncate-hover-text-test
  (testing "Empty string"
    (is (= "" (variable-hover/truncate-hover-text ""))))

  (testing "Within both caps"
    (is (= "a\nb\nc" (variable-hover/truncate-hover-text "a\nb\nc"))))

  (testing "At the line cap"
    (let [s (coll/join-to-string "\n" (repeat 40 "x"))]
      (is (= s (variable-hover/truncate-hover-text s)))))

  (testing "Past the line cap"
    (let [s (coll/join-to-string "\n" (repeat 41 "x"))
          expected (str (coll/join-to-string "\n" (repeat 40 "x")) "\n...")]
      (is (= expected (variable-hover/truncate-hover-text s)))))

  (testing "At the line-length cap"
    (let [line (apply str (repeat 200 "a"))]
      (is (= line (variable-hover/truncate-hover-text line)))))

  (testing "Past the line-length cap"
    (let [line (apply str (repeat 201 "a"))
          expected (str (apply str (repeat 200 "a")) "...")]
      (is (= expected (variable-hover/truncate-hover-text line)))))

  (testing "Both caps together"
    (let [long-line (apply str (repeat 250 "y"))
          lines (assoc (vec (repeat 44 "short")) 10 long-line)
          s (coll/join-to-string "\n" lines)
          truncated-long-line (str (apply str (repeat 200 "y")) "...")
          short-lines (vec (repeat 40 "short"))
          expected-lines (assoc short-lines 10 truncated-long-line)
          expected (str (coll/join-to-string "\n" expected-lines) "\n...")]
      (is (= expected (variable-hover/truncate-hover-text s))))))

;; -----------------------------------------------------------------------------
;; variable-hover-region
;; -----------------------------------------------------------------------------

(deftest variable-hover-region-guards-test
  (testing "Not suspended"
    (is (nil? (region-at nil proj-path "health" 0))))

  (with-suspension
    (testing "Different file sends no request"
      (is (nil? (region-at suspension-frame "/main/other.script" "health" 0)))
      (is (coll/empty? (evaluate-requests requests))))

    (testing "No identifier at cursor"
      (is (nil? (region-at suspension-frame proj-path "  " 0))))

    (testing "Expression rejected by both contexts yields no region"
      (is (nil? (region-at suspension-frame proj-path "unknown_var" 0)))
      (is (= ["hover" "watch"] (mapv #(get-in % [:arguments :context]) (evaluate-requests requests))))))

  (with-suspension
    (testing "Buffer without a project path sends no request"
      (is (nil? (region-at (assoc suspension-frame :file nil) nil "health" 0)))
      (is (coll/empty? (evaluate-requests requests))))))

(deftest variable-hover-region-test
  (with-suspension
    (testing "Leaf value region shape"
      (is (= (data/map->CursorRange
               {:from (->Cursor 0 0)
                :to (->Cursor 0 6)
                :type :debug-variable
                :hoverable true
                :expr-text "health"
                :variable {:name "health" :value "100" :type "number" :variablesReference 0}
                :suspension-frame (select-keys suspension-frame [:debug-session :snapshot :frame-id])
                :content {:type :plaintext :value "health = 100"}})
             (region-at suspension-frame proj-path "health" 0))))

    (testing "Hover inspects in the hover context of the selected frame"
      (is (= {:expression "health" :context "hover" :frameId 42}
             (:arguments (peek (evaluate-requests requests))))))

    (testing "Nil-valued variable produces a region"
      (is (= "nil_var = nil" (get-in (region-at suspension-frame proj-path "nil_var" 0) [:content :value]))))

    (testing "Dotted chain is inspected as one expression"
      (let [expr "self.weapon_popup.scale_default"
            region (region-at suspension-frame proj-path expr 20)]
        (is (= "self.weapon_popup.scale_default = 1" (get-in region [:content :value])))
        (is (= (->Cursor 0 31) (:to region)))
        (is (= expr (:expression (:arguments (peek (evaluate-requests requests))))))))

    (testing "Table value preloads its first level only"
      (let [variable (:variable (region-at suspension-frame proj-path "self" 1))]
        (is (= (children 1) (:children variable)))
        (is (variable-tree/expandable-value? variable))
        (is (coll/not-any? #(= 2 (get-in % [:arguments :variablesReference])) @requests))))

    (testing "Empty table is shown as text, not as a tree"
      (let [region (region-at suspension-frame proj-path "empty" 0)
            variable (:variable region)]
        (is (= [] (:children variable)))
        (is (not (variable-tree/expandable-value? variable)))
        (is (= "empty = {}" (get-in region [:content :value])))))

    (testing "Expression rejected by the hover context is evaluated as a watch"
      (let [region (region-at suspension-frame proj-path "self.pos.x" 9)]
        (is (= "self.pos.x = 12.5" (get-in region [:content :value])))
        (is (= {:expression "self.pos.x" :context "watch" :frameId 42}
               (:arguments (peek (evaluate-requests requests)))))))))

(deftest same-frame-test
  (let [session-a (atom {})
        session-b (atom {})
        snapshot {:generation 1 :threadId 7}
        frame {:debug-session session-a :snapshot snapshot :frame-id 42}]
    (is (variable-hover/same-frame? frame frame))
    (is (variable-hover/same-frame? frame (assoc frame :file "/main/player.script")))
    (is (not (variable-hover/same-frame? frame (assoc frame :frame-id 43))))
    (is (not (variable-hover/same-frame? frame (assoc frame :snapshot {:generation 2 :threadId 7}))))
    (testing "Sessions are compared by identity, so equal snapshots of another session differ"
      (is (not (variable-hover/same-frame? frame (assoc frame :debug-session session-b)))))
    (is (not (variable-hover/same-frame? frame nil)))
    (is (not (variable-hover/same-frame? nil nil)))))

(deftest variable-hover-region-stale-suspension-test
  (with-suspension
    (dap/control! session "continue")
    (is (= [:continued] (dap-util/take-event! events)))
    (testing "Resolution after resume sends no request and yields no region"
      (let [evaluate-count (count (evaluate-requests requests))]
        (is (nil? (region-at suspension-frame proj-path "health" 0)))
        (is (= evaluate-count (count (evaluate-requests requests))))))))

(deftest variable->string-test
  (with-suspension
    (is (= (coll/join-to-string "\n" ["{ -- table: 0x01"
                              "  weapon_popup = { -- table: 0x02"
                              "    scale_default = 1"
                              "  },"
                              "  speed = 4.5"
                              "}"])
           (dap/variable->string session (:snapshot suspension-frame)
                                 {:value "table: 0x01" :variablesReference 1})))
    (is (= "100" (dap/variable->string session (:snapshot suspension-frame)
                                       {:value "100" :variablesReference 0})))))
