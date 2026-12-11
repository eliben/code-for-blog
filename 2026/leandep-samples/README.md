# leandep-samples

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
