# Naut verification on December 4

## Push 3 Capture

The still and GIF plot the shared show and Studio API counts from the ordinary Push 3 User Mode replay at Tolglow `b1aee1a1228efe7ef2c2c29b5d2e739155c7a65e` and Afterglow `36bc3acb5bd0ef9dcd9fc0b81e04e13639f98924`. Virtual CoreMIDI input supplied the six button events. The GIF advances through the recorded events at presentation speed. [Browser and native replay results](https://github.com/tolgraven/tolglow/pull/1155#issuecomment-7397555307)

## Audio shape worker

Both trials used synthetic 48 kHz input and Cloud’s candidate-only stage timing harness. The M4 Pro ran macOS 27.2.1 and Microsoft OpenJDK 25.0.2 with the same host wrapper, 768 MiB heap and declared two processors as the earlier uninstrumented run. Each trace starts with an 180 BPM warmup, followed by 24 measured shape results at 70 BPM and 24 at 180 BPM. For each tempo, the instrumented worker records handoff-to-acquire, acquire-to-first-entry, finish wall and CPU time, and gaps between jobs. The JSON files summarize late results and the last result in each batch. The trace rows are for attribution. The original paced comparison remains the acceptance evidence. [Exact recipe](https://github.com/tolgraven/tolglow/tree/57d9f5b1633e3e3e62e77249ba163414bca3ce75) · [Uninstrumented benchmark](https://github.com/tolgraven/tolglow/pull/1120#issuecomment-7396390834)
