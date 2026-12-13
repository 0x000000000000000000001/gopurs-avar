# gopurs-avar

Go adaptation of PureScript's `avar` library (`Effect.AVar` and
`Effect.Aff.AVar`), providing thread-safe asynchronous variables with
JavaScript FFI parity preserved in `src/Effect/AVar.js`.

## Local Go development

This checkout is part of the gopurs library family. Use the
[local Go development guide](../gopurs/README.md#develop-one-library-locally)
for toolchain setup, sibling dependencies, Spago configuration (`spago.yaml`),
and Go commands.

Run the test suite in Release or Dev mode:

```sh
./bin/test
./bin/test --dev
```

## Overview

- `Effect.AVar`: low-level `Effect` interface (`empty`, `new`, `put`, `tryPut`,
  `take`, `tryTake`, `read`, `tryRead`, `kill`, `status`, `isEmpty`,
  `isFilled`, `isKilled`).
- `Effect.Aff.AVar`: `Aff` wrappers for asynchronous `AVar` operations.

## Documentation

Module documentation is
[published on Pursuit](https://pursuit.purescript.org/packages/purescript-avar).
Usage examples are in [test/Main.purs](./test/Main.purs).
