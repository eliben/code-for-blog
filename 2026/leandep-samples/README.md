# leandep-samples

`VectSample.lean` defines a length-indexed `Vect` using `nil` and `cons`.
`Vect.zipWith` requires both inputs to have the same length and preserves that
length in its result.

`VectorSample.lean` uses Lean's built-in `Vector` with `#v[...]` literals and
`Vector.zipWith` to demonstrate the same length guarantees.

`MatrixSample.lean` uses [hex-matrix](https://github.com/leanprover/hex-matrix)
to multiply a 2 × 3 matrix by a 3 × 2 matrix, with the dimensions checked by
Lean. Comments include the library's matrix representation and multiplication
definition.

Build the samples and their dependencies first:

```sh
lake build
```

Run the samples' `#eval` checks:

```sh
lake env lean VectSample.lean
lake env lean VectorSample.lean
lake env lean MatrixSample.lean
```

Run the executables:

```sh
lake exe vect-sample 4
lake exe vector-sample
lake exe matrix-sample
```

The argument to `vect-sample` is the vector length.
