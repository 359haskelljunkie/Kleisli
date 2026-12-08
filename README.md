# Kleisli `<@)))><`

*A small autonomous ecosystem in Haskell: fish with coinductive Mealy machine brains. An experiment in functional programming, category theory and artificial life.*

<p align="center">
 <img width="1344" height="756" alt="Kleisli" src="https://github.com/user-attachments/assets/2877852f-916a-42d9-b53f-8aea2d6f8af1" />
</p>

---

## What is Kleisli?

**Kleisli** is a virtual aquarium written in Haskell, in which every fish has its own degrees of freedom.

The fish perceive their surroundings, make decisions, look for food, avoid predators, rest, interact with one another and reproduce. They all share a single world, but each one follows its own behavioural logic.

The project is an experiment. Its aim is to show how ideas from **functional programming and category theory** can be expressed in a working program.
Conway's *Game of Life* and John von Neumann's **Theory of Self-Reproducing Automata** inspired me to explore these mathematical models in Haskell.

<img width="696" height="1000" alt="Theory of Self-Reproducing Automata" src="https://github.com/user-attachments/assets/5decf352-9283-45c8-a8c3-e74d510ce7c6" />

Rather than treating fish as objects with mutable internal state, the project explores a different approach: behaviour is a pure function, and memory is passed explicitly from one step to the next.

The aquarium is rendered entirely with ASCII characters in the terminal.

## The brain: a coinductive Mealy machine

The central idea of the project is the brain of each fish:

```haskell
newtype Brain = Brain (Percept -> (Decision, Brain))
```

This type describes a Mealy machine:

- **Percept**: what the fish perceives of its surroundings.
- **Decision**: the action it takes.
- **Brain**: the next state of its brain.

The brain receives a percept, produces a decision and returns its next self.

A fish has no mutable state. Its memory (hunger, energy, goal, mood) is immutable and lives in the closure of the next `Brain`: each step returns a new brain instead of altering the old one.

This recursive structure is coinductive. Mealy machines are coalgebras for the functor

$$F(X) = A \to (B \times X)$$

where $A$ is the set of inputs, $B$ is the set of outputs and $X$ is the set of states. The final coalgebra of this functor is $\nu X.\, A \to B \times X$, that is, the causal functions on streams $A^{\omega} \to B^{\omega}$. The `Brain` type realises exactly this structure.

The type does not create the behaviour by itself. It provides a framework of pure transitions that are explicit, composable and easier to study mathematically. The behaviour itself comes from the rules inside the brain.

## Why the name Kleisli?

The current `Brain` is pure, and randomness is supplied through the percept. A natural next step is to describe the brain with Kleisli arrows:

```haskell
newtype BrainM m = BrainM (Percept -> m (Decision, BrainM m))
```

With `m = State Gen`, for example, randomness becomes part of the brain itself. This is where the project gets its name.

## Current features

- Autonomous fish with their own behavioural states
- Coinductive representation of the brain via `Brain`
- Perception of the environment and decision-making
- Predator and prey interactions
- Food generation and consumption
- Hunger, energy and behavioural dynamics
- Social behaviour and reproduction
- Ageing, death and a limited population
- A shared simulated environment
- ASCII visualisation in the terminal
- Written entirely in Haskell

## Future development

Kleisli is a work in progress. The current aquarium is only a starting point.

Several directions look promising.

### 1. Genomes and evolution

The fish's `Traits` will become their genome.

At birth, new fish will inherit their parents' traits, with mutations introducing genetic variety. Natural selection, shaped by the environment and by predators, will gradually mould the population.

The architecture of the brain can stay unchanged, while the parameters and behavioural rules it embodies evolve.

### 2. Neuroevolution

A small neural network, represented as a pure function, could be built into the brain:

```haskell
Percept -> Decision
```

Instead of specifying every behavioural rule in advance, the fish could develop their own decision-making strategies through evolution, selection and mutation.

### 3. Independent agents and concurrency

At present the simulation advances on a single global clock.

A future version could give each fish its own thread with `forkIO`, using `STM` to coordinate access to the shared environment.

This would allow a different model of autonomy to be explored: independent agents that interact without relying on a single global clock.

### 4. Types and formal constraints on behaviour

Behavioural states could be represented with GADTs or indexed types.

The aim is to encode the permitted transitions between states in the type system, so that invalid transitions cannot be expressed and therefore do not compile.

### 5. Functional reactive programming (FRP)

The Yampa library offers another interesting direction. The brain could be represented as a signal function:

```haskell
SF Percept Decision
```

This would connect the behaviour of the aquarium to arrows and functional reactive systems.

### 6. Planning with Cofree structures

The `Cofree` structure could be used to represent a tree of possible future decisions.

This would let fish do more than react to their surroundings: they could explore the consequences of their actions and choose how to behave on that basis.

### 7. Randomness and effects in the brain

Moving to `BrainM m` (see "Why the name Kleisli?") would make randomness part of the brain and allow other effects to be explored in the same way.

## Technologies

- Language: Haskell
- Compiler: GHC
- Build system: Cabal
- Dependencies: `base`, `array`
- Visualisation: ASCII graphics in the terminal

No external graphics libraries are used.

## Getting started

Requirements: **GHC** and **Cabal**.

```bash
cabal build
cabal run myFish
```

Press Ctrl-C to stop the simulation.

## The idea

The interesting question is not simply how to simulate a single fish.

The interesting question is how much autonomy, behaviour and interaction can emerge from a relatively small system of types, functions and mathematical structures.

**Kleisli** is an attempt to explore that question, one fish at a time.

An ongoing experiment at the intersection of Haskell, functional programming, category theory and artificial life.
