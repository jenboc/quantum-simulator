# Quantum Circuit Simulator

A quantum computing simulator written in Haskell (GHC2024, Cabal 3.0).

This project provides a framework for representing and simulating quantum systems,
with an emphasis on type safety, mathematical correctness and composability.

## Features

This simulator provides functionality for

- **Quantum States:** representing and manipulating multi-qubit state vectors.
- **Linear Operators:** constructing and manipulating operators that act on quantum states.
- **Projection Measurements:** measuring observables and sampling measurement outcomes according to their associated probabilities
- **Quantum Circuits:** building and simulating quantum circuits.

The implementation uses Haskell's type-level naturals in order to represent the
dimensions of quantum states at the type level.

## Building from Source

The project makes use of Cabal as its build system.

To build the library:
```
cabal build
```

To run the test suite:
```
cabal test
```

## Documentation and Examples

API documentation is available through Haddock.

To generate the documentation locally:
```
cabal haddock
```

Additionally, there are usage examples in the `examples/` directory which
demonstrates how to assemble state vectors, linear operators and quantum circuits,
alongside a demonstration of superdense coding and quantum teleportation.

To run an example:
```
cabal run <example-name>
```
For specific information about the examples see `examples/README.md`.

## Future Features

- Benchmark these examples against simulated qiskit circuits.
- Make improvements to the core mathematics library.
- Create circuit diagrams from circuit representations.
