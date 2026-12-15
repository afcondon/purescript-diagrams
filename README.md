# purescript-diagrams

A PureScript port of the core of Haskell's
[diagrams](https://diagrams.github.io/): envelopes, traces, affine
transformations, composition (`<>`, `beside`, `hcat`, `grid` …) and an SVG
backend.

## Demo: factorization diagrams

**<https://afcondon.github.io/purescript-diagrams/>**

Every number drawn as its prime factorization, after Brent Yorgey's
`Diagrams.TwoD.Factorization` in diagrams-contrib (and his
[original post](https://mathlesstraveled.com/2012/10/05/factorization-diagrams/)).
The page is in `demo/`; build it with `make` there, which bundles into
`demo/public/`.

## Build and test

```sh
spago build
spago test
```
