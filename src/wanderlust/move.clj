(ns wanderlust.move
  "Move protocol re-exports and helpers."
  (:require [wanderlust.protocols :as p]))

(def apply-move p/apply-move)
(def move-type p/move-type)
(def unwrap-move p/unwrap-move)

(defn move?
  "True if x implements the IMove protocol."
  [x]
  (satisfies? p/IMove x))
