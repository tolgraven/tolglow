# Quantized cue packet replay

The same owner commands ran against Tolglow master `7c839b8c6d191c2a01847c4265217006ae7638f9` and the recovered lease guard at `5be145e9eaca7a94788a0accbdd113f1d8bdef3e`, both paired with Afterglow `dde534b4618eab0747e04ef53177df9b087c9127`. The guard has the same source bytes at integration head `7dffa77e`.

The harness drives 651 logical show ticks 25 ms apart, captures two universes at each tick, then compares the complete ArtDMX byte streams and resulting launch receipts. The sink encodes the 1,302 packets in consistent universe and sequence order. It never opens a UDP socket. The time axis is show time. These results verify output equivalence and do not measure wall time.

Two persistent cues enter the queue first. A Push hold joins them and later releases at 2.5 s. A web hold with no heartbeat expires while waiting for beat 32 and its output stays at zero. All channel transitions and terminal receipts are recorded in the JSON files. A stock and candidate run each produced SHA-256 `1196bf83db63132d66599684a866ae0278d7f859cbc24f75bf52eb150784e0c2`.

To reproduce, resolve the pinned Leiningen development classpath into a text file. Run `bash verify.sh <tolglow-repo> <afterglow-repo> 7c839b8c 5be145e9 dde534b4 <classpath-file>` on a Linux host with JDK 21 and a writable tmpfs. The exit status of the byte comparison covers every packet. The chart and animation read only the recorded channel transitions.
