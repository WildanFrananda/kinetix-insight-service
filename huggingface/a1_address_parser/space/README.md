---
title: Indonesian Address Parser (CRFSuite)
emoji: 📍
colorFrom: blue
colorTo: indigo
sdk: static
app_file: index.html
pinned: false
license: odbl
models:
- WildanFrananda/indonesian-address-crf
datasets:
- WildanFrananda/indonesian-address-synthetic
short_description: Client-side CRFSuite parser for messy Indonesian addresses
---

# Indonesian Address Parser — Static Demo

Zero-backend, zero-Python interactive demo for [`WildanFrananda/indonesian-address-crf`](https://huggingface.co/WildanFrananda/indonesian-address-crf) trained in pure R (`crfsuite` 0.4.2).

- Runs exact linear-chain CRF Viterbi decoding and forward-backward marginal confidence in the browser (< 1 ms) using weights exported from commit `cbe8b510a9b54c5700c4f3bf1a75ff7d987e912f` (`address.crfsuite`, zero `.rds`).
- Compares CRFSuite predictions side-by-side against the gazetteer + regex baseline on any Indonesian free-text address.
- Never sleeps (static hosting).
