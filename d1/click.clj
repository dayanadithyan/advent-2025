(ns secret-entrance
  (:require [clojure.string :as str]))

;; the dial is the finite cyclic group ℤ₁₀₀
;; positions are equivalence classes modulo 100

(def modulus 100)

(defn mod100
  ;; canonical representative of ℤ₁₀₀
  [x]
  (mod (+ x modulus) modulus))

(defn parse-line
  ;; each rotation is an element of ℤ acting on ℤ₁₀₀
  ;; Lk ↦ −k, Rk ↦ +k
  [line]
  (let [[_ dir n] (re-matches #"([LR])(\d+)" line)
        k (Long/parseLong n)]
    (if (= dir "L") (- k) k)))

;; ---------- part 1 ----------
;; count how many *states* equal 0 after each group action

(defn password-part-1
  [rotations]
  (->> rotations
       (map parse-line)
       (reductions
        ;; group action: p ↦ p + Δ  (mod 100)
        (fn [pos delta]
          (mod100 (+ pos delta)))
        50)
       ;; drop the initial state
       rest
       ;; count fixed points at 0
       (filter zero?)
       count))

;; ---------- part 2 ----------
;; count how many *times* the path crosses the residue class 0
;; this is a winding-number–like quantity, not a group invariant

(defn zero-crossings
  ;; number of integers congruent to 0 mod 100
  ;; in the half-open interval (a, a+Δ]
  [a delta]
  (let [b (+ a delta)]
    (cond
      (pos? delta)
      ;; count multiples of 100 strictly greater than a and ≤ b
      (- (quot b modulus)
         (quot a modulus))

      (neg? delta)
      ;; symmetric case for negative direction
      (- (quot a modulus)
         (quot b modulus))

      :else 0)))

(defn password-part-2
  [rotations]
  (let [deltas (map parse-line rotations)]
    (:count
     (reduce
      (fn [{:keys [pos count]} delta]
        (let [cross (zero-crossings pos delta)
              new-pos (mod100 (+ pos delta))]
          {:pos new-pos
           ;; total crossings = path crossings + endpoint if it lands on 0
           :count (+ count cross (if (zero? new-pos) 1 0))}))
      {:pos 50 :count 0}
      deltas))))

;; ---------- entry point ----------

(defn solve
  [input]
  (let [lines (str/split-lines input)]
    {:part-1 (password-part-1 lines)
     :part-2 (password-part-2 lines)}))
