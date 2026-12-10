# leandep-samples

`VectSample.lean` defines a length-indexed `Vect` using `nil` and `cons`.
`Vect.zipWith` requires both inputs to have the same length and preserves that
length in its result.

`VectorSample.lean` uses Lean's built-in `Vector` with `#v[...]` literals and
`Vector.zipWith` to demonstrate the same length guarantees.

Run the samples' `#eval` checks:

```sh
lake env lean VectSample.lean
lake env lean VectorSample.lean
```

Build and run the executables:

```sh
lake build
lake exe vect-sample 4
lake exe vector-sample
```

The argument to `vect-sample` is the vector length.
