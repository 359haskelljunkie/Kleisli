> ⚠️ **ВНИМАНИЕ: В процес на разработка**
>
> В момента се извършват съществени промени по основния файл на MyFish. Текущата версия на кода е експериментална и може временно да не функционира.
>
> Моля, имайте предвид, че това не е стабилна версия за използване. Работата по промените продължава.

Повече информация и как да се върне до изпълнима версия в issues. 

# Kleisli `<@)))><`

*A small autonomous ecosystem in Haskell: fish with independent brains, physical bodies, collective behaviour and heritable traits. An experiment in functional programming, category theory and artificial life.*

<p align="center">
 <img width="1344" height="756" alt="Kleisli" src="https://github.com/user-attachments/assets/2877852f-916a-42d9-b53f-8aea2d6f8af1" />
</p>

---

## What is Kleisli?

**Kleisli** is a virtual aquarium written entirely in Haskell. It is an experiment in artificial life, exploring how autonomous agents can emerge from a system of functional transitions, mathematical structures and interacting rules.

Each fish has its own brain, memory, physical characteristics and behavioural tendencies. Fish perceive their surroundings, make decisions, search for food, avoid predators, rest, interact with other fish and reproduce.

They inhabit a shared world, but each follows its own behavioural logic.

The project draws inspiration from Conway's *Game of Life* and John von Neumann's **Theory of Self-Reproducing Automata**. It explores these ideas through the perspective of functional programming and category theory.

<img width="696" height="1000" alt="Theory of Self-Reproducing Automata" src="https://github.com/user-attachments/assets/5decf352-9283-45c8-a8c3-e74d510ce7c6" />

Rather than modelling fish as objects with mutable state, Kleisli represents their behaviour through explicit transitions. Memory is passed from one step to the next, while the world evolves through successive simulation steps.

The result is a small ecosystem in which individual behaviour and collective dynamics interact.

## Architecture: Brain, Body and World

The simulation separates three fundamental aspects of an autonomous fish:

- **Brain** — perception, memory, planning and decision-making.
- **Body** — physical movement, acceleration, turning, momentum and locomotion.
- **World** — the shared environment in which all agents interact.

The brain decides what the fish should do. The body translates that decision into physical movement. The world provides the conditions and consequences of those actions.

This separation allows behavioural logic and physical dynamics to evolve independently.

## The brain: a Mealy machine in a Kleisli category

The central abstraction of the project is the brain of each fish:

```haskell
newtype BrainM m = BrainM { runBrainM :: Percept -> m (Decision, BrainM m) }
```

- **Percept**: what the fish perceives of its surroundings.
- **Decision**: the action selected by the brain.
- **BrainM m**: the next state of the brain, with effects represented by the monad `m`.

The brain receives a percept, produces a decision and returns its next self. Its memory is immutable and carried forward through the next brain.

The structure corresponds to a Mealy-machine-style coalgebra for the functor:

$$F(X) = A \to T(B \times X)$$

where:

- $A$ represents inputs;
- $B$ represents outputs;
- $X$ represents the state;
- $T$ represents computational effects.

In Kleisli, the effect monad is `RandM`, a small state monad over a random-number generator. Randomness is therefore explicit and composable within the brain's computation.

The type encodes the transition structure; the actual behaviour emerges from the rules implemented inside the brain.

## Decisions as a tree

Each simulation step, a brain constructs a small planning structure using `Cofree [] ActionStep`.

Candidate actions include fleeing, hiding, hunting, feeding, resting and wandering.

Each candidate carries a utility score. The brain evaluates the available alternatives and selects an action according to their relative utility.

This is utility-based planning over candidate actions, rather than a full search through simulated future worlds.

## Physical movement and locomotion

Fish are not simply repositioned according to their decisions. Their bodies have their own physical dynamics.

The movement model includes:

- Turning and directional control.
- Thrust and acceleration.
- Drag and momentum.
- Environmental current.
- Segmented body movement, with a chain-like spine.
- Burst-and-glide locomotion.

The segmented body allows the fish's silhouette to respond to its movement and direction, rather than behaving like a rigid symbol moving across the screen.

Burst-and-glide behaviour introduces alternating periods of active propulsion and gliding, giving movement a more organic character.

## Collective behaviour

Fish can also respond to one another.

Schooling behaviour is built around three familiar principles:

- **Separation** — avoiding excessive proximity to neighbouring fish.
- **Alignment** — adjusting direction to match nearby individuals.
- **Cohesion** — maintaining proximity to the group.

Together, these behaviours produce coordinated movement without requiring a central controller for the school.

## Evolution and inheritance

<img width="1800" height="949" alt="Kleisli evolution" src="https://github.com/user-attachments/assets/a58a4bcb-8fa4-4994-92d6-620266c13021" />

Each fish carries a collection of heritable `Traits` that influence its physical and behavioural characteristics.

Offspring inherit traits from their parents, with small random mutations introducing variation between generations.

Traits influence properties such as speed, force, hunger, perception, fear and boldness. These characteristics involve trade-offs: greater physical capabilities can carry higher energy costs.

Predation, hunger, ageing and survival shape the population over time.

Evolution is therefore not a separate animation or predefined sequence. It is an ongoing consequence of inheritance, variation and environmental pressure.

## Current features

- Autonomous fish with individual brains and behavioural memory.
- Brain architecture based on `BrainM RandM`.
- Mealy-machine-style state transitions.
- Explicit random effects through `RandM`.
- Utility-based planning with `Cofree [] ActionStep`.
- Separate brain, body and world responsibilities.
- Physical movement with turning, thrust, drag and momentum.
- Segmented body movement and spine-chain dynamics.
- Burst-and-glide locomotion.
- Schooling behaviour: separation, alignment and cohesion.
- Predators, prey and hiding behaviour.
- Hunger, energy, ageing and death.
- Reproduction with inherited traits and random mutations.
- Food, bubbles and environmental water current.
- Coloured ASCII terminal visualisation.
- Braille rendering mode using 2×4 dot cells.
- Live population and simulation statistics.

## Future development

Kleisli is an ongoing experiment. Its current ecosystem provides a foundation for more complex environmental and behavioural systems.

### 1. A dynamic environment

The next step is to make the world itself more autonomous:

- Growing and spreading aquatic vegetation.
- Food resources that appear, accumulate and become depleted.
- Spatial variation in oxygen concentration.
- Changing local currents and water circulation.
- Vegetation-based shelters and hiding places.
- Localised food sources that attract nearby fish.

The environment should not merely provide a background for the agents. It should actively influence their survival and behaviour.

### 2. More sophisticated cognition

Fish could develop more individual behavioural characteristics:

- Distinct personalities and behavioural tendencies.
- Memory of previously discovered food sources.
- Familiarity with safe and dangerous locations.
- Learning from encounters with predators.
- Exploration and adaptation based on past experience.

### 3. Neuroevolution

A small neural network, represented as a pure function `Percept -> Decision`, could eventually replace some hand-written behavioural rules and evolve alongside the physical traits of the fish.

### 4. Real lookahead

The current planning structure could evolve into a search through simulated future states, allowing fish to evaluate the potential consequences of their actions.

### 5. More complex ecological interactions

The ecosystem could develop more sophisticated relationships between populations, environmental resources, competition, predation and reproduction.

### 6. Time travel

Because the simulation advances through explicit state transitions, storing previous world states would make it possible to rewind, replay and inspect the history of the ecosystem.

## Technologies

- **Language:** Haskell
- **Compiler:** GHC
- **Build system:** Cabal
- **Dependencies:** `base`, `array`
- **Randomness:** custom `RandM`
- **Planning:** `Cofree []`
- **Visualisation:** coloured ASCII and Braille terminal rendering

No external graphics libraries are used.

## Getting started

Requirements: **GHC** and **Cabal**.

```bash
cabal build
cabal run kleisli
```

Press `Ctrl-C` to stop the simulation.

## The idea

The interesting question is not simply how to simulate a fish.

It is how much autonomy, complexity and interaction can emerge from a relatively small system of types, functions and mathematical structures.

What happens when independent agents share an environment, make decisions, compete for resources, cooperate, reproduce and evolve?

**Kleisli** is an attempt to explore that question, one fish at a time.

An ongoing experiment at the intersection of Haskell, functional programming, category theory and artificial life.
