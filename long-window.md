# Saved shows and long timeline windows

Run `long-window.clj` from a checkout of Tolglow `2027358f71b484439cc622079afe369b8d194cc9` paired with Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. Use Java 21 and the project's Leiningen test classpath. With both checkouts beside each other:

```sh
lein with-profile +test run -m clojure.main /path/to/long-window.clj
```

The fixture creates two synthetic schema-2 saves, opens them on an isolated owner and reads the timeline over a loopback Studio WebSocket. It opens no physical output or MIDI device. The retained output records the query result in each restored meter and compares fixed requests with the following window.

The UI's coarsest standard step is 256 phrases. A configured starting window can also request an exact count such as 400 bars. In a meter with one bar per phrase, relative zoom steps return to the standard ladder after leaving a custom 400-bar starting window. A fixed 400-bar query remains available.
