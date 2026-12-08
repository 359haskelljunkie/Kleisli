
# Kleisli `<@)))><`

*A small autonomous ecosystem in Haskell: fish with Kleisli-arrow brains and heritable traits. An experiment in functional programming, category theory and artificial life.*

<p align="center">
 <img width="1344" height="756" alt="Kleisli" src="https://github.com/user-attachments/assets/2877852f-916a-42d9-b53f-8aea2d6f8af1" />
</p>

---

## What is Kleisli?

**Kleisli** is a virtual aquarium written in Haskell, in which every fish has its own degrees of freedom.

The fish perceive their surroundings, make decisions, look for food, hide from predators, rest, socialise and reproduce. They share a single world, but each one follows its own behavioural logic and carries its own heritable traits.

The project is an experiment. Its aim is to show how ideas from **functional programming and category theory** can be expressed in a working program.
Conway's *Game of Life* and John von Neumann's **Theory of Self-Reproducing Automata** inspired me to explore these models in Haskell.

<img width="696" height="1000" alt="Theory of Self-Reproducing Automata" src="https://github.com/user-attachments/assets/5decf352-9283-45c8-a8c3-e74d510ce7c6" />

Rather than treating fish as objects with mutable state, the project explores a different approach: behaviour is a pure function, and memory is passed explicitly from one step to the next.

The aquarium is rendered entirely with coloured ASCII characters in the terminal.

## The brain: a Mealy machine in a Kleisli category

The central idea of the project is the brain of each fish:

```haskell
newtype BrainM m = BrainM { runBrainM :: Percept -> m (Decision, BrainM m) }
```

- **Percept**: what the fish perceives of its surroundings.
- **Decision**: the action it takes.
- **BrainM m**: its next brain, with effects in the monad `m`.

The brain receives a percept, produces a decision and returns its next self. A fish has no mutable state: its memory (hunger, energy, goal, mood) is immutable and lives in the closure of the next brain.

Mealy machines with effects in a monad $T$ are coalgebras for the functor

$$F(X) = A \to T(B \times X)$$

where $A$ is the set of inputs, $B$ is the set of outputs and $X$ is the set of states. `BrainM` is this structure. In Kleisli, $T$ is `RandM`, a small state monad over a random-number generator, so randomness is part of the brain itself. That is where the project gets its name.

The type does not create the behaviour by itself. It provides a framework of pure transitions that are explicit and composable. The behaviour comes from the rules inside the brain.

## Decisions as a tree

Each tick, a brain builds a small decision tree (a hand-made `Cofree []` structure) of candidate plans: flee, hide, hunt, feed, rest, wander. Every step carries a utility score, and the best path through the tree is chosen by a fold. This is utility-based planning, not yet a search through simulated futures.

## Evolution

<img width="1800" height="949" alt="kleisli" src="https://github.com/user-attachments/assets/a58a4bcb-8fa4-4994-92d6-620266c13021" />

The fish's `Traits` (speed, force, hunger rate, sight, fear and boldness) act as a genome. Offspring inherit the average of their parents' traits with small random mutations. Speed and sight cost energy, so no trait is free, and predators, hunger and age shape the population.

## Current features

- Fish with their own behavioural states and heritable traits
- Brains as `BrainM RandM`: Mealy machines in a Kleisli category
- Predators, prey and hiding in kelp
- Hunger, energy, ageing and death
- Reproduction with inheritance and mutation
- Food, bubbles and a gentle water current
- Coloured ASCII visualisation with live statistics
- Written entirely in Haskell

## Future development

Kleisli is a work in progress. The current aquarium is only a starting point.

### 1. Neuroevolution

A small neural network, represented as a pure function `Percept -> Decision`, could be built into the brain and evolved instead of hand-written rules.

### 2. Independent agents and concurrency

At present the simulation advances on a single global clock. Each fish could instead run in its own thread with `forkIO`, using `STM` to coordinate access to the shared world.

### 3. Types and formal constraints on behaviour

Behavioural states could be represented with GADTs or indexed types, so that invalid transitions cannot be expressed and therefore do not compile.

### 4. Functional reactive programming

The Yampa library offers another direction: the brain as a signal function `SF Percept Decision`.

### 5. Real lookahead

The decision tree could grow from hand-scored plans into a search over simulated futures, so that fish weigh the consequences of their actions.

### 6. Time travel

Because `step` is a pure function, keeping the past states of the world would let the player rewind and replay the aquarium.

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
cabal run kleisli
```

Press Ctrl-C to stop the simulation.

## The idea

The interesting question is not simply how to simulate a single fish.

The interesting question is how much autonomy, behaviour and interaction can emerge from a relatively small system of types, functions and mathematical structures.

**Kleisli** is an attempt to explore that question, one fish at a time.

An ongoing experiment at the intersection of Haskell, functional programming, category theory and artificial life.
