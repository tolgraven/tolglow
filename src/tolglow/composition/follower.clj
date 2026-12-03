(ns tolglow.composition.follower
  "A second-order follower (#914): a slew with bounded acceleration. A move
  from position x0 with velocity v0 reaches its target at rest in the least
  time with |acceleration| <= a and, once it has turned towards the target,
  |velocity| <= v. Its plan is a short list of constant-acceleration segments
  fixed when the move starts, so the position is a closed form of elapsed time
  (any frame rate gives the same value at the same instant), it is continuous
  in position and velocity, and it ends exactly on the target.

  Units are the caller's: a linked knob uses its 0-1 range and beats, so the
  speed limit is range per beat and the acceleration range per beat². Every
  function here is pure and samples any instant without previous frames.")

(def ^:private min-room
  "The least room a brake plans for, so a move that starts at a bound moving
  out of it stops there at once instead of dividing by zero."
  1.0e-12)

(defn- toward
  "Segments [[duration acceleration]] that bring a move dist (>= 0) ahead,
  starting at velocity u along that direction, to rest there. a limits the
  acceleration towards the target; b, at least a, limits braking a velocity
  that would carry the move away from or past it. ahead and behind are the
  room to the bounds either way: braking that the limits cannot fit before a
  bound is raised just enough to stop there, so the move never runs into it
  at speed."
  [dist u v a b ahead behind]
  (let [stop-a (/ (* u u) (* 2.0 a))]
    (cond
      ;; Moving away: brake to rest, inside the room behind, then come back from rest.
      (neg? u)
      ;; Already at the bound behind, it stops there within a vanishing instant.
      (let [brake (max b a (/ (* u u) (* 2.0 (max behind min-room))))
            back (/ (* u u) (* 2.0 brake))]
        (into [[(/ (- u) brake) brake]] (toward (+ dist back) 0.0 v a b (+ ahead back) (- behind back))))

      ;; Too fast to stop at the target within a: brake harder, up to b.
      (and (pos? u) (> stop-a dist))
      (let [brake (max b a)
            stop (/ (* u u) (* 2.0 brake))]
        (if (<= stop dist)
          [[(/ (- dist stop) u) 0.0] [(/ u brake) (- brake)]]
          ;; Still past it: stop inside the room ahead, then come back from rest.
          (let [brake (max brake (/ (* u u) (* 2.0 (max ahead dist min-room))))
                over (- (/ (* u u) (* 2.0 brake)) dist)]
            (into [[(/ u brake) (- brake)]]
                  (map (fn [[dt acc]] [dt (- acc)]))
                  (toward over 0.0 v a b (+ dist over behind) (- ahead dist over))))))

      :else
      (let [peak (Math/sqrt (+ (* a dist) (/ (* u u) 2.0)))]
        (if (<= peak v)
          [[(/ (- peak u) a) a] [(/ peak a) (- a)]]
          (let [first-a (if (< u v) a (- a))
                d1 (/ (- (* v v) (* u u)) (* 2.0 first-a))
                d3 (/ (* v v) (* 2.0 a))]
            [[(/ (Math/abs (- v u)) a) first-a] [(/ (- dist d1 d3) v) 0.0] [(/ v a) (- a)]]))))))

(defn plan
  "The segments [[duration acceleration] ...] of a move from x0 at velocity v0
  to target with speed limit v (> 0) and acceleration limit a (> 0). brake (at
  least a) limits slowing a velocity that points away from or past the target,
  and lo/hi bound the position: the move brakes into a bound rather than
  running into it. Empty when it is already at rest on the target."
  ([x0 v0 target v a] (plan x0 v0 target v a a Double/NEGATIVE_INFINITY Double/POSITIVE_INFINITY))
  ([x0 v0 target v a brake lo hi]
   (let [x0 (double x0) v0 (double v0) target (double target) v (double v) a (double a)
         brake (max a (double brake))
         d (- target x0)]
     (if (and (zero? d) (zero? v0))
       []
       (let [s (if (zero? d) (if (pos? v0) 1.0 -1.0) (Math/signum d))
             ahead (if (pos? s) (- (double hi) x0) (- x0 (double lo)))
             behind (if (pos? s) (- x0 (double lo)) (- (double hi) x0))]
         (into [] (comp (remove (fn [[dt _]] (<= dt 0.0))) (map (fn [[dt acc]] [dt (* s acc)])))
               (toward (Math/abs d) (* s v0) v a brake ahead behind)))))))

(defn duration
  "How long a planned move takes."
  [segments]
  (reduce + 0.0 (map first segments)))

(defn state
  "[position velocity] at elapsed time t (>= 0) of a planned move from x0 at
  v0. From the end of the plan on, exactly [target 0.0]. A caller retaining
  the plan can pass its precomputed duration."
  ([x0 v0 target segments t] (state x0 v0 target segments t (duration segments)))
  ([x0 v0 target segments t duration]
   (let [t (max 0.0 (double t))]
     (if (>= t duration)
       [(double target) 0.0]
       (loop [x (double x0) v (double v0) t t [[dt acc] & more :as pending] segments]
         (cond
           (empty? pending) [(double target) 0.0]
           (< t dt) [(+ x (* v t) (* 0.5 acc t t)) (+ v (* acc t))]
           :else (recur (+ x (* v dt) (* 0.5 acc dt dt)) (+ v (* acc dt)) (- t dt) more)))))))
