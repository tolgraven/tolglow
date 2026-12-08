(ns tolglow.surface.step-gate
  "Editing a running launch's step gate and run length, shared by Push 3's
  spread mode and Studio's running cue detail (#1433). The gate itself is
  Afterglow's `:system :steps {:pattern [bool …] :step {:beats|:bars n}}`,
  set with `:instance/steps-set`; nil means every step is open.")

(def step-count
  "Steps an editor shows: one per Push pad on a row."
  8)

(def duration-ladder
  "Run lengths offered, shortest first, in bars (beats with Shift on Push)."
  [1 2 4 6 8 12 16 32])

(defn row-pattern
  "A gate pattern as an editor edits it: repeated out to eight steps when
  shorter (it sounds the same: the gate repeats it), kept whole when longer."
  [pattern]
  (cond (nil? pattern) (vec (repeat step-count true))
        (< (count pattern) step-count) (vec (take step-count (cycle pattern)))
        :else (vec pattern)))

(defn step-pattern
  "The eight steps shown for a gate (nil: every step open): its first eight
  steps, a shorter pattern repeated as the gate plays it."
  [gate]
  (subvec (row-pattern (:pattern gate)) 0 step-count))

(defn toggle-step
  "The :instance/steps-set :steps after flipping step x on gate, with step as
  the step length when the gate has none: nil (no gate) once every step is
  open."
  [gate x step]
  (let [pattern (row-pattern (:pattern gate))
        pattern (assoc pattern x (not (nth pattern x)))]
    (when-not (every? true? pattern)
      {:pattern pattern :step (or (:step gate) step)})))
