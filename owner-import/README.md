# Which thread checks the content hash?

The probe calls the public recorder/store! on one thread and processes the next show tick on a second named thread. Instrumentation records calls to content-hash and delegates every call to the original digest implementation. Both imports are accepted and the stored bundles equal the originals. In the archived implementation the show tick hashes all rows for both a one-row control and a default-size 4,096-row recording. This is a placement check. The output contains no estimate of frame time.

Run on Tolglow 7f89bf8ab2e73d9157a0f2031597be35740c01e4 with its pinned Afterglow c1e1e216f964eb74882ae6bc77d393f8455c13a9, from the Tolglow checkout.

```sh
java -Djava.awt.headless=true -cp "$(lein classpath)" clojure.main /path/to/owner-import/store-capture.clj
```

[Measured calls](output.edn)
