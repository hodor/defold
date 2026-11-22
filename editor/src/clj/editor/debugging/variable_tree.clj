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

(ns editor.debugging.variable-tree
  "Tree view presenting a hovered debugger value in the code editor popup.

  Items are debug adapter variable maps with :name, :value and
  :variablesReference. The first level of the hovered table is supplied up
  front; deeper levels are fetched from the debugger on first expansion, off
  the JavaFX thread, and are discarded when the suspension they belong to
  has ended."
  (:require [cljfx.fx.button :as fx.button]
            [cljfx.fx.h-box :as fx.h-box]
            [cljfx.fx.label :as fx.label]
            [cljfx.fx.region :as fx.region]
            [editor.debugging.dap :as dap]
            [editor.debugging.variable-hover :as variable-hover]
            [editor.future :as future]
            [editor.markdown-view :as markdown-view]
            [editor.ui :as ui]
            [service.log :as log])
  (:import [java.util Collection]
           [javafx.scene.control TreeItem TreeView]
           [javafx.scene.input Clipboard ClipboardContent]))

(set! *warn-on-reflection* true)

(declare make-variable-tree-item)

(defn- set-children! [^TreeItem tree-item suspension-frame variables]
  (.setAll (.getChildren tree-item)
           ^Collection (mapv #(make-variable-tree-item suspension-frame %) variables)))

(defn- load-children! [^TreeItem tree-item {:keys [debug-session snapshot] :as suspension-frame} reference]
  (future/io
    (try
      (let [variables (dap/variables debug-session snapshot reference)]
        (ui/run-later
          (if (some? variables)
            (set-children! tree-item suspension-frame variables)
            (.clear (.getChildren tree-item)))))
      (catch Exception exception
        (log/warn :msg "Failed to fetch debugger variables" :exception exception)
        (ui/run-later
          (.clear (.getChildren tree-item)))))))

(defn make-variable-tree-item
  "Return a tree item for the adapter variable map `variable`.

  Expandable variables get a placeholder child that is replaced by the
  table's entries on first expansion, or immediately when `variable` carries
  preloaded :children."
  ^TreeItem [suspension-frame variable]
  (let [tree-item (TreeItem. variable)
        children (:children variable)]
    (cond
      (some? children)
      (set-children! tree-item suspension-frame children)

      (variable-hover/expandable? variable)
      (do (.add (.getChildren tree-item) (TreeItem.))
          (ui/observe-once (.expandedProperty tree-item)
                           (fn [_ _ _]
                             (load-children! tree-item suspension-frame (:variablesReference variable))))))
    tree-item))

(defn expandable-value?
  "Return true when `variable` holds a table with at least one entry.

  `variable` is a map returned by
  `editor.debugging.variable-hover/resolve-variable`."
  [variable]
  (and (variable-hover/expandable? variable)
       (pos? (count (:children variable)))))

(defn- copy-to-clipboard! [text]
  (.setContent (Clipboard/getSystemClipboard)
               (doto (ClipboardContent.)
                 (.putString ^String text))))

(defn- copy-variable! [{:keys [debug-session snapshot]} variable]
  (if-not (variable-hover/expandable? variable)
    (copy-to-clipboard! (str (:value variable)))
    (future/io
      (try
        (let [text (dap/variable->string debug-session snapshot variable)]
          (ui/run-later (copy-to-clipboard! text)))
        (catch Exception exception
          (log/warn :msg "Failed to fetch debugger variables" :exception exception))))))

(defn describe-hover-variables-cell
  "Return the cell description for a hover tree row.

  Rows show name = value, with a row-hover Copy button that puts the row's
  value (nested structure for tables) on the clipboard. Rows still loading
  render empty."
  [suspension-frame variable]
  (if (nil? variable)
    {:text nil :graphic nil}
    (let [{:keys [name value]} variable]
      {:text nil
       :graphic {:fx/type fx.h-box/lifecycle
                 :alignment :center-left
                 :children [{:fx/type fx.label/lifecycle :text (str name)}
                            {:fx/type fx.label/lifecycle :text " = " :style-class ["label" "equals"]}
                            {:fx/type fx.label/lifecycle :text (str value)}
                            {:fx/type fx.region/lifecycle :h-box/hgrow :always}
                            {:fx/type fx.button/lifecycle
                             :style-class ["md-code-block-button" "debug-hover-copy-button"]
                             :graphic markdown-view/copy-icon
                             :on-action (fn [_] (copy-variable! suspension-frame variable))}]}})))

(def ^:private hover-tree-cell-height 24.0)

(def ^:private hover-tree-insets-height
  "Vertical space the TreeView adds around its rows."
  4.0)

(def ^:private hover-tree-max-height 600.0)

(def ^:private hover-tree-max-width 640.0)

(def ^:private hover-tree-mono-char-width
  "Average glyph advance of the hover font.

  Measured for $default-font-mono at $md-font-size (base/_typography.scss);
  recalibrate if either changes."
  8.2)

(def ^:private hover-tree-row-extra-width
  "Horizontal space a row needs beyond its text.

  Covers the disclosure arrow, one level of child indentation, the copy
  button, and view insets."
  96.0)

(defn- variable-row-text-length
  [{:keys [name value]}]
  (+ (count (str name))
     3 ; " = "
     (count (str value))))

(defn make-expression-tree-view
  "Return a TreeView presenting `variable` for the code editor hover popup.

  `variable` is a map returned by
  `editor.debugging.variable-hover/resolve-variable`. The view is at least
  `min-width` wide, sized to show the whole first level of the table, capped
  by `hover-tree-max-width`/`-height` and by `available-height`, the screen
  space the popup can grow into."
  ^TreeView [suspension-frame variable {:keys [^double min-width ^double available-height]}]
  (let [children (:children variable)
        row-count (inc (count children))
        row-height (* hover-tree-cell-height row-count)
        content-height (+ hover-tree-insets-height row-height)
        height (min content-height hover-tree-max-height available-height)
        root-length (variable-row-text-length variable)

        max-text-length
        (transduce (map variable-row-text-length) max root-length children)

        text-width (* hover-tree-mono-char-width max-text-length)
        content-width (+ hover-tree-row-extra-width text-width)
        width (-> content-width (max min-width) (min hover-tree-max-width))]
    (doto (TreeView.)
      (.setId "debug-hover-variables")
      (ui/customize-tree-view! {:double-click-expand true})
      (.setShowRoot true)
      (.setFixedCellSize hover-tree-cell-height)
      (.setRoot (doto (make-variable-tree-item suspension-frame variable)
                  (.setExpanded true)))
      (.setPrefWidth width)
      (.setPrefHeight height))))
