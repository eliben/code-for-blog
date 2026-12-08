# leandep-samples

`VectSample.lean` defines a length-indexed `Vect` using `nil` and `cons`.
`Vect.zipWith` requires both inputs to have the same length and preserves that
length in its result.

Run the sample's `#eval` checks:

```sh
lake env lean VectSample.lean
```

Build and run the executable:

```sh
lake build
lake exe vect-sample 4
```

The argument is the vector length.
