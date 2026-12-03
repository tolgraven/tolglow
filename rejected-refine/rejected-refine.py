from pathlib import Path
import sys

path = Path(sys.argv[1])
source = path.read_text()
old = """      (let [d (fn [lag] (difference values span lag))
            best (apply min-key d (range low (inc high)))]
        (if (or (= best low) (= best high))
          (double best)
          (let [left (d (dec best)) center (d best) right (d (inc best))
"""
new = """      (let [[best center]
            (loop [lag (inc low) best low best-score (difference values span low)]
              (if (> lag high)
                [best best-score]
                (let [score (difference values span lag)]
                  ;; As with min-key, the later lag wins equal scores.
                  (if (< best-score score)
                    (recur (inc lag) best best-score)
                    (recur (inc lag) lag score)))))]
        (if (or (= best low) (= best high))
          (double best)
          (let [left (difference values span (dec best))
                right (difference values span (inc best))
"""
assert source.count(old) == 1
sys.stdout.write(source.replace(old, new))
