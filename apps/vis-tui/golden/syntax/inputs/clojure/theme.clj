(ns com.blockether.vis.tui.theme
  "Lanterna adapter for internal `com.blockether.vis.tui.shared-theme` tokens."
  (:require [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.tui.shared-theme :as theme])
  (:import [com.googlecode.lanterna TextColor$RGB]))

(def active-theme-id (atom theme/default-theme-id))

(def system-color-scheme
  "The color scheme of the system, `:light` or `:dark`, that the `auto` theme follows.
   `set-system-color-scheme!` is its only writer."
  (atom :light))

(defn set-system-color-scheme!
  "Record the color scheme of the system. `apply-theme!` reads it for the `auto` theme."
  [scheme]
  (reset! system-color-scheme (if (= :dark scheme) :dark :light)))

(defonce
  ^{:doc
    "The count of theme applications. `apply-theme!` is its only writer. An open dialog
     compares it to paint again after a change that the dialog did not make."}
  theme-revision
  (atom 0))

(defn follows-system?
  "True when the preference `theme-id` follows the color scheme of the system. That is
   the `auto` preference, and also an id that names no theme: a stored theme that is
   gone must not hold one fixed palette."
  [theme-id]
  (when-let [id (some-> theme-id
                        name)]
    (or (= theme/auto-theme-id id) (not (contains? (theme/theme-registry) id)))))

(defn- resolve-theme-id
  "The theme id that the preference `theme-id` names. A preference that follows the
   system names the theme for the color scheme of the system."
  [theme-id]
  (if (follows-system? theme-id)
    (get theme/auto-theme-ids @system-color-scheme)
    (or (some-> theme-id
                name)
        theme/default-theme-id)))

(def default-theme (theme/theme @active-theme-id))

(def default-palette (:palette default-theme))

(def default-fonts (:fonts default-theme))

(def default-widths (:widths default-theme))

(def default-spacing (:spacing default-theme))

(defn- rgb*
  [theme-map token]
  (let [[r g b] (theme/color theme-map token)]
    (TextColor$RGB. r g b)))

(defn- rgb [token] (rgb* default-theme token))
