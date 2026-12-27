---
title: Global min-cut with parity constraint on the edges
tags: algorithms, min-cut
---

In a discussion with [Patrick Lin](https://scholar.google.com/citations?user=tOAXPTYAAAAJ&hl=en), a nice problem was born.

Let $\delta(S)$ to be the set of edges with exactly one endpoint in $S$. $\delta^-(S)$ to be the set of edges with its head in $S$ and tail in $V\setminus S$.
Given a non-negative weighted graph, we define the cut function $f:2^V\to \R^+$ to be $f(S) = \sum_{e\in \delta(S)} w(e)$.
For directed graphs, $f(S) = \sum_{e\in \delta^-(S)} w(e)$.
$f(S)$ is called the value of the cut $S$.

Let $k$ be a constant, we consider the following problem.

::: Problem
  Give a graph and $k$ set of edges $F_1,\ldots,F_k$, $a_1,\ldots,a_k,b$. Find a cut $S$ satisfies that $|\delta(S)\cap F_i|\equiv {a_i} \pmod b$ for all $i$, and the value is minimized. 
:::
We give a reduction for undirected graphs with $b=2$ to the following problem.

::: {.Problem title="submodular minimization under congruence constraints"}
  Given $T_1,\ldots,T_k$ and a submodular function $f$. Find a set $S$ such that $|T_i\cap S| \equiv a_i\pmod b_i$, and $f(S)$ is minimized. 
:::

The above problem is known as submodular minimization under congruence constraints. It is known to be solvable in polynomial time under certain conditions on the $b_i$'s [@NageleSZ18]. In particular, for fixed $k$ and a common constant prime-power modulus. Bounded powers of the same prime also work by enumerating compatible residues modulo the largest power.

Patrick showed the following construction. Create a new graph $G'$ as follows. 
For each $uv$ in $E$, split it into edges $ux$, $xy$, $yv$, $w(ux)=w(yv)=1+\sum_{e\in E}w(e)$, and $w(xy)=w(uv)$. 
Let $T_i$ contains the vertex $x$ and $y$ if $uv\in F_i$.  
We now solve the submodular minimization under congruence constraints problem on input $f$, which is the cut function for $G'$, and same $a_1,\ldots,a_k$ and $b_1=\cdots=b_k=2$. If no feasible set exists or the optimum exceeds the total original weight, report infeasibility. 