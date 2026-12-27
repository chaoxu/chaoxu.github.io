---
title: Is the gas enough?
tags: algorithm
---

I have been trying to use the more general frameworks when I encounter dynamic programming questions, so I can demonstrate the power of abstraction later on.

::: Problem
  Let $D=(V,A)$ be a directed acyclic graph. $w(e)$ is the weight of an arc. For an $\alpha\geq 0$, a $s-t$ path $e_1,\ldots,e_m$ is called a $\alpha$-deficient path if $\sum_{i=1}^k w(e_i) + \alpha \geq 0$ for all $1 \leq k\leq m$. Find the smallest $\alpha$, such that there is a $\alpha$-deficient $s-t$ path.
:::
One can view this problem as how much gas would one require to travel from $s$ to $t$. If one knows how much gas one can gain or lose between arcs.


Let $D(v)$ be the value of the minimum deficiency path from $v$ to $t$, and $D(t)=0$.

\[
D(v) = \min_{(v,u)\in A} \max(D(u)-w((v,u)),0)
\]
for $v\ne t$ (with $\min\emptyset=\infty$).

Because the graph is acyclic, there is a nice ordering allowing us to compute this nicely. 

This is an instance of the best weight problem [@Huang08advanceddynamic] on $[0,\infty]$ using the semiring of nondecreasing maps fixing $\infty$, with pointwise minimum and composition, zero the constant $\infty$, and one the identity. Arc $e$ acts by $f_e(x)=\max(x-w(e),0)$, with $f_e(\infty)=\infty$. Composition distributes over minimum on both sides since the maps preserve binary minima. Apply the path maps to zero.

Can we extend the problem to directed graphs with cycles? For walks on a finite graph, with terminal requirement zero, the best initial gas stabilizes after finitely many iterations depending on the graph and weights. Erase a first repeated-vertex segment of nonpositive total weight whenever encountered. This preserves feasibility. If no repetition remains, the walk is simple. Otherwise the first remaining repetition closes a positive simple cycle after a simple prefix. Once feasible, this cycle can be repeated until there is enough gas for a fixed simple continuation to $t$. There are only finitely many simple paths and prefix-cycle choices. Each feasible choice attains its minimum initial gas, given by the largest deficit through that path or through the first cycle traversal, including the empty prefix. Thus some finite walk attains the optimum whenever $t$ is reachable. This argument concerns walks only.



