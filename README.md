# Desktop Timeline section-position replay

The browser used Chromium `156.0.8078.79` with the optimized Studio assets from `8a743d3236f3cdb2ccd4ed7a75331f925b8190a1`. The synthetic Timeline host was Tolglow `d7e38a797dd16bce3c00e7599dd9ab3594f194e6` with Afterglow `b80b3452fd36fa34712bffc4abcf3521f6c6c5ee`. The QA source was `ffc8e42274a289d7af5a6046672f5d9cc5ab470e`. [Revisions and asset hashes](revisions.txt)

The section replay ran the stock comparison at 120 BPM, then changed the tempo through Studio and repeated it at 96 BPM. The greatest section start errors were 0.016 CSS px for confirmed sections, 0.297 px for predicted sections at 120 BPM, and 0.174 px for predicted sections at 96 BPM. The observer reported zero faults. [Readbacks and coordinates](section-replay.json)

The stock desktop run passed the 120 BPM section check and reached its tempo-accuracy assertion. It measured 124.139 BPM against 120 BPM, outside the existing three-percent tolerance. The separate replay covers the section comparison at both tempos. [Stock result](stock-desktop-report.json) · [19 focused Node tests](node-tests.log)

The GIF loops between two Chromium screenshots captured during the section replay. [120 BPM](sections-120.png) · [96 BPM](sections-96.png)
