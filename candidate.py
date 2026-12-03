from pathlib import Path
import sys

path = Path(sys.argv[1])
source = path.read_text()
old = """  (let [end (alength values) start (- end span)]
    (loop [j start sum 0.0]
      (if (= j end) sum
          (let [delta (- (aget values j) (aget values (- j lag)))]
            (recur (inc j) (+ sum (* delta delta))))))))"""
new = """  (let [end (alength values) start (unchecked-subtract end span)]
    (loop [j start sum 0.0]
      (if (= j end) sum
          (let [delta (- (aget values j) (aget values (unchecked-subtract j lag)))]
            (recur (unchecked-inc j) (+ sum (* delta delta))))))))"""
assert source.count(old) == 1
source = source.replace(old, new)
source = source.replace(
    '  "Squared difference of the last span samples against those lag earlier."',
    '  "Squared difference of the last span samples against those lag earlier.\n'
    '  The searches bound span and lag by the sample array."',
    1,
)
sys.stdout.write(source)
