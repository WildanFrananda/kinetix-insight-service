---
title: Indonesian Address Parser (R + CRFSuite)
emoji: 🇮🇩
colorFrom: blue
colorTo: indigo
sdk: docker
app_port: 7860
license: odbl
models:
- WildanFrananda/indonesian-address-crf
datasets:
- WildanFrananda/indonesian-address-synthetic
short_description: Pure-R CRFSuite parser for messy Indonesian addresses
---

# Indonesian Address Parser — Shiny for R Demo

Interactive pure-R Shiny Space demonstrating `WildanFrananda/indonesian-address-crf` (`crfsuite`) side-by-side against the gazetteer baseline on arbitrary Indonesian free-text addresses.

No `.rds` files are loaded; the Space fetches `address.crfsuite`, `gazetteer.json`, and `manifest.json` from a pinned Hugging Face commit SHA at container build time.
