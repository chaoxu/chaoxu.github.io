---
title: Shortest string distinguishing two regular languages
tags: DFA
---

Let $D_0$ and $D_1$ be two DFAs with $n$ and $m$ states, such that $L(D_0)\neq L(D_1)$.

There exist a string of length at most $n+m-2$ in the symmetric difference of $L(D_0)$ and $L(D_1)$.

Take the disjoint union over the common alphabet. Start with accepting and rejecting states separated. In each round split classes according to the classes reached on each letter. After $r$ rounds two states are together exactly when they agree on every word of length at most $r$, by induction on the first letter. A stable partition never changes. We start with two nonempty classes since the languages differ, so the start states separate in at most $n+m-2$ rounds.