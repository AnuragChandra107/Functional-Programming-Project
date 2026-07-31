# ♟️ Dominoes AI in Haskell

> A functional programming project implementing an intelligent Dominoes-playing agent in Haskell using recursive algorithms, immutable data structures and strategic decision-making.

![Haskell](https://img.shields.io/badge/Haskell-Functional%20Programming-purple)
![AI](https://img.shields.io/badge/Game-AI-blue)
![Functional](https://img.shields.io/badge/Paradigm-Functional-success)
![University of Sheffield](https://img.shields.io/badge/University-Sheffield-red)

---

# Overview

This project was developed as part of a Functional Programming module at the **University of Sheffield**.

The objective was to design and implement an intelligent Dominoes-playing agent capable of making strategic decisions throughout a match.

Rather than simply selecting a valid move, the AI evaluates the current board state, scoring opportunities and possible winning moves before determining the optimal domino to play.

The project demonstrates how functional programming techniques can be applied to implement game logic and decision-making using immutable data structures and recursive algorithms.

---

# Features

- ♟️ Complete Dominoes game logic
- 🧠 Intelligent AI player
- 🎯 Strategic move selection
- 📊 Score evaluation
- 📍 Board state management
- 🃏 Domino validation
- 📈 Highest scoring move calculation
- 🏆 Winning move prediction
- 🔁 Recursive functional algorithms
- ⚡ Immutable data structures

---

# Project Architecture

The project models the Dominoes game using custom functional data types including:

- Domino
- Board
- Player
- Hand
- History
- Scores

These structures allow the game state to be represented and manipulated without mutable state, following functional programming principles. :contentReference[oaicite:2]{index=2}

---

# Core Functionality

## ♟️ Game Engine

Implemented a complete Dominoes game engine including:

- Board management
- Turn handling
- Domino placement
- Move validation
- Game progression
- Match simulation

---

## 📊 Score Calculation

Implemented scoring logic for the 3s and 5s variant of Dominoes.

Features include:

- Board score calculation
- Chipping-out scoring
- Highest scoring move evaluation
- Winning score prediction

---

## 🎯 Move Validation

The project validates every move before it is played by checking:

- Whether the domino exists in the player's hand
- Whether it can legally be placed
- Which side of the board it can be played on
- Previous board history

---

## 🧠 Intelligent Player Strategy

A smarter Dominoes player was developed that attempts to maximise performance by:

- Selecting the highest-scoring legal move
- Identifying moves that reach winning scores
- Evaluating both ends of the board
- Prioritising strategic openings
- Choosing between multiple scoring opportunities

This extends beyond a simple rule-based player by evaluating potential outcomes before selecting a move. :contentReference[oaicite:3]{index=3}

---

## 🔁 Functional Programming

The project makes extensive use of functional programming concepts including:

- Pure functions
- Pattern matching
- Recursion
- Algebraic data types
- Higher-order functions
- Immutable state
- List comprehensions
- Function composition

---

# Technologies Used

- Haskell
- Functional Programming
- Recursive Algorithms
- Immutable Data Structures

---

# Repository Structure

```
Dominoes-AI-Haskell/

│
├── DomsMatch.hs
├── Design_Document.pdf
├── README.md
└── LICENSE
```

---

# My Contribution

This project was implemented individually as part of a Functional Programming module.

Key contributions include:

- Designing the Dominoes game logic
- Implementing recursive algorithms
- Developing an intelligent move-selection strategy
- Creating custom scoring functions
- Implementing board validation logic
- Designing the AI player behaviour
- Producing the accompanying design and testing documentation

---

# Skills Demonstrated

- Functional Programming
- Haskell
- Algorithm Design
- Game AI
- Recursion
- Pattern Matching
- Immutable Data Structures
- Software Design
- Problem Solving

---

# What I Learned

This project strengthened my understanding of functional software development by applying Haskell to a complete game implementation.

Key learning outcomes included:

- Designing software using immutable data
- Developing recursive algorithms
- Applying functional programming principles
- Building intelligent decision-making strategies
- Structuring modular Haskell applications

---

# Future Improvements

Potential future enhancements include:

- Minimax search
- Alpha-Beta pruning
- Monte Carlo Tree Search
- Improved opponent modelling
- Performance optimisation
- Interactive graphical interface

---

# Acknowledgements

Developed as part of the Functional Programming module at the **University of Sheffield**.

---

# License

This repository is shared for educational and portfolio purposes.