# Quantum Circuit Simulator

A quantum computing simulator written in Haskell.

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
cabal test
```

To run the test suite:
```
cabal test
```

To run the examples:
```
cabal run <example-name>
```
For specific information about the examples, see `examples/README.md`

## Documentation

API documentation is available through Haddock.

To generate the documentation locally:
```
cabal haddock
```

## Future Features

- Benchmark these examples against simulated qiskit circuits.
- Make improvements to the core mathematics library.
- Create circuit diagrams from circuit representations.
