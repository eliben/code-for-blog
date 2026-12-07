# leandep-samples

`Main.lean` defines a length-indexed `Vect` using `nil` and `cons`.
`Vect.zipWith` requires both inputs to have the same length and preserves that
length in its result.

Run the sample's `#eval` checks:

```sh
lake env lean Main.lean
```

Build and run the executable:

```sh
lake build
lake exe leandep-samples
```
