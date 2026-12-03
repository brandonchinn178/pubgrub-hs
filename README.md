# pubgrub-organic

[![GitHub Actions](https://img.shields.io/github/actions/workflow/status/brandonchinn178/pubgrub-organic/ci.yml?branch=main)](https://github.com/brandonchinn178/pubgrub-organic/actions?query=branch%3Amain)
[![](https://img.shields.io/hackage/v/pubgrub-organic)](https://hackage.haskell.org/package/pubgrub-organic)

PubGrub is a high performance version resolution algorithm with good error messages, it finds a set of packages and versions that satisfy all the constraints of a set of packages and their transitive dependencies. This algorithm was originally developed for [Dart](https://medium.com/@nex3/pubgrub-2fb6470504f), but it's been ported to other languages as well; the [Rust](https://github.com/pubgrub-rs/pubgrub) implementation is used by uv and is slated to be used in cargo.

References:
* https://nex3.medium.com/pubgrub-2fb6470504f
* https://deepwiki.com/pubgrub-rs/pubgrub/3.2-the-pubgrub-algorithm

A [`pubgrub`](https://hackage.haskell.org/package/pubgrub) Haskell implementation already exists, but is mostly AI generated. This project provides a human-written implementation, no artificial ingredients included.
