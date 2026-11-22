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

(ns editor.debugging.variable-hover
  "Debugger values of expressions hovered in the code editor.

  Resolves an identifier or dotted identifier chain (e.g. \"self.field\")
  hovered while the debugger is suspended, and builds a hoverable region for
  it. Values come from the debug adapter's hover context, which reads
  variables and raw table entries without running Lua. Expressions the hover
  context rejects, such as fields of userdata or fields reached through
  __index, are evaluated in the watch context. Resolution performs blocking
  debugger requests, so callers run these functions off the JavaFX thread."
  (:require [clojure.string :as string]
            [editor.code.data :as data]
            [editor.debugging.dap :as dap]
            [util.coll :as coll]))

(set! *warn-on-reflection* true)

(def ^:private max-hover-lines 40)
(def ^:private max-hover-line-length 200)

(defn expandable?
  "Return true when the variable refers to a table the debugger can expand.

  `variable` is a map with :variablesReference."
  [variable]
  (pos? (long (or (:variablesReference variable) 0))))

(defn render-value
  "Return hover text for `expr-text` holding `value`.

  `value` is the adapter's display string."
  [expr-text value]
  (str expr-text " = " value))

(defn truncate-hover-text
  "Cap `s` to a bounded number of lines of bounded length.

  Keeps at most `max-hover-lines` lines of at most `max-hover-line-length`
  characters each, appending an ellipsis where content was cut."
  [s]
  (let [lines (string/split-lines s)
        truncated-lines? (> (count lines) max-hover-lines)

        capped-lines
        (cond-> (coll/into-> lines [] (take max-hover-lines))
          truncated-lines? (conj "..."))]
    (->> capped-lines
         (map (fn [line]
                (if (> (count line) max-hover-line-length)
                  (str (subs line 0 max-hover-line-length) "...")
                  line)))
         (coll/join-to-string "\n"))))

(defn- evaluate [{:keys [debug-session snapshot frame-id]} expr-text]
  (try
    (dap/hover debug-session snapshot frame-id expr-text)
    (catch Exception _
      (try
        (dap/watch debug-session snapshot frame-id expr-text)
        (catch Exception _
          nil)))))

(defn resolve-variable
  "Resolve `expr-text` in the frame described by `suspension-frame`.

  `suspension-frame` is a map of :debug-session, :snapshot and :frame-id.
  Returns a variable map with :name (the expression text), :value (the
  adapter's display string), :variablesReference and, for expandable values,
  :children holding the first level of table entries. Returns nil when the
  suspension is stale or the expression does not evaluate.

  Blocks; call off the UI thread."
  [{:keys [debug-session snapshot] :as suspension-frame} expr-text]
  (when-some [result (evaluate suspension-frame expr-text)]
    (let [variable
          {:name expr-text
           :value (:result result)
           :type (:type result)
           :variablesReference (or (:variablesReference result) 0)}]
      (if-not (expandable? variable)
        variable
        (when-some [children
                    (try
                      (dap/variables debug-session snapshot (:variablesReference variable))
                      (catch Exception _
                        nil))]
          (assoc variable :children (vec children)))))))

(defn- display-value [variable]
  (if (and (expandable? variable)
           (coll/empty? (:children variable)))
    "{}"
    (:value variable)))

(defn evaluated-region
  "Return a hoverable :debug-variable region presenting `variable`.

  `variable` is a map returned by `resolve-variable`, shown over
  `cursor-range`. The region keeps the session, snapshot and frame id of
  `suspension-frame`, so the popup can expand nested tables in the same
  suspension and the editor can drop the region once that frame is no
  longer the one being inspected."
  [suspension-frame variable cursor-range]
  (data/map->CursorRange
    {:from (:from cursor-range)
     :to (:to cursor-range)
     :type :debug-variable
     :hoverable true
     :expr-text (:name variable)
     :variable variable
     :suspension-frame (select-keys suspension-frame [:debug-session :snapshot :frame-id])
     :content {:type :plaintext
               :value (truncate-hover-text (render-value (:name variable) (display-value variable)))}}))

(defn same-frame?
  "Return true when two suspension frame maps denote the same frame.

  Compares the session by identity, then the snapshot and frame id."
  [a b]
  (and (some? a)
       (some? b)
       (identical? (:debug-session a) (:debug-session b))
       (= (:snapshot a) (:snapshot b))
       (= (:frame-id a) (:frame-id b))))

(defn variable-hover-region
  "Return a hoverable region for the debug value of `expr`, or nil.

  `expr` is an identifier expression from
  `editor.code.data/identifier-expression-at-cursor`. Returns nil when the
  expression does not resolve or `proj-path` is not the file of the
  suspended frame.

  Blocks; call off the UI thread."
  [suspension-frame proj-path expr]
  (when (and (some? suspension-frame)
             (some? proj-path)
             (= proj-path (:file suspension-frame)))
    (when-some [{:keys [text cursor-range]} expr]
      (when-some [variable (resolve-variable suspension-frame text)]
        (evaluated-region suspension-frame variable cursor-range)))))
