---
title: Minimum cost zero skew tree
tags: series-parallel, tree
---

::: Problem
  Let $T$ be a rooted tree with real costs $c(e)$ and length lower bounds $\ell(e)$ on each edge $e$. The common root-to-leaf length $t$ is given. We are interested in compute a function $f$, such that $f(e)\geq \ell(e)$, for any root to leaf path $P$, $\sum_{e\in P} f(e)=t$ and $\sum_{e\in E} c(e)f(e)$ is minimized. 
:::
This is the [zero skew tree problem](http://theory.cs.uni-bonn.de/info5/steinerkompendium/node27.html) where the tree is fixed.

Here we solve this problem in linear time by reducing it to minimum cost flow on a 2-terminal series-parallel graph. For the related capacitated minimum-cost maximum flow problem on series-parallel graphs, see [@Booth1993416].

$C(v)$ denote the set of all the children of $v$. 

For $vu\in E(T)$, and $u\in C(v)$, the graph $P(vu)$ is the parallel connection of one single edge with cost $c(vu)$, lower bound $\ell(vu)$, infinite upper bound and a series-parallel graph $S(u)$.
Let the graph $S(v)$ for $v\in V(T)$ to be the series connection of $P(vu)$ for all $u\in C(v)$(the connection can be ordered arbitrarily).

The base case is when $u$ does not have any children, and $P(vu)$ is just a single edge with two terminals. 

Let $G=S(r)$, where $r$ is the root of $T$. There is a bijection between the edges in $T$ and the edges in $G$. 

Finding the minimum cost flow of value $t$ in $G$ with the two terminals gives us the desired solution by going back to the original edge using the bijection.

For each two-terminal component store its minimum value $L$, cost $C$ there, and marginal cost $p$. Its minimum cost at $x\ge L$ is $C+p(x-L)$. A single edge gives $(\ell,c\ell,c)$. In series, $L=\max_i L_i$, $C=\sum_i(C_i+p_i(L-L_i))$ and $p=\sum_i p_i$, since all components carry the same value. In parallel, $L=\sum_i L_i$, $C=\sum_i C_i$ and $p=\min_i p_i$, since we can send all surplus along a cheapest component. Reject $t<L$ at the root. Propagate the chosen values down the decomposition to recover $f$. If the tree consists only of the root, feasibility means $t=0$.

