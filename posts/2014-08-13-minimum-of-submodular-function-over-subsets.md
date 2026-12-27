---
title: Minimum of submodular function over family of subsets
tags: submodular
---

::: Theorem
  Let $L$ and $L'$ be two lattices. If $f:L \to \R$ is a submodular function and $P:L'\to 2^{L}$ is a function such that each $P(X)$ is nonempty, $f$ attains its minimum there, and if $X\in P(A)$ and $Y\in P(B)$, then $X\wedge Y\in P(A\wedge B)$ and $X\vee Y\in P(A\vee B)$. Then $f_P:L'\to \R$ defined as 
  \[
  	f_P(X) = \min_{Y\in P(X)} f(Y)
  \]
  is submodular. 
:::
::: Proof
  Let $X^* \in \argmin_{Y\in P(X)} f(Y)$ and $Y^* \in \argmin_{Y'\in P(Y)} f(Y')$;
  note since $X^*\in P(X)$ and $Y^*\in P(Y)$, we have $X^*\vee Y^* \in P(X\vee Y)$ and $X^*\wedge Y^* \in P(X\wedge Y)$.
  \[\begin{aligned}
  f_P(X) + f_P(Y) &= f(X^*) + f(Y^*)\\
                  &\geq f(X^* \vee Y^*) + f(X^*\wedge Y^*)\\
                  &\geq f((X\vee Y)^*) + f((X\wedge Y)^*)\\
                  &= f_P(X\vee Y) + f_P(X\wedge Y)
  \end{aligned}\]
:::
This is quite useful, for starters, it proves that we can create a monotone submodular function from any submodular function.

::: Theorem
  Let $f:2^V\to \R$ be a submodular function on a finite set $V$, then $f_*,f^*:2^V\to \R$ defined as 
  \[\begin{aligned}
  	f_*(X) &= \min \{f(Y)|Y\subseteq X\}\\
  	f^*(X) &= \min \{f(Y)|X\subseteq Y\}
  \end{aligned}\] 
  are submodular, with $f_*$ nonincreasing and $f^*$ nondecreasing.
:::
A practical application is to generalize the cut function. Consider for a directed graph $G=(V,E)$. We would define $\delta^+(A)$ to be the set of out going edges from $A$ to $V\setminus A$. $f=|\delta^+|$ is a submodular function. An alternate definition for $f$ is the minimum number of edges to be removed so there is no path from $A$ to $V\setminus A$.

A simple generalization is when we only care about $T\subset V$. We can define $f_T(A)$ to be the minimum number of edges to be removed so there is no path from $A$ to $T\setminus A$. Amazingly(or not surprisingly, depending on your intuition), $f_T$ is also a submodular function by invoking the next theorem, which is a direct corollary of our first theorem.

::: Theorem
  Let $f:2^V\to \R$ be a submodular function, then $f_T:2^T\to \R$ defined as 
  \[
  	f_T(X) = \min \{f(Y)\mid Y\subseteq V,\ Y\cap T=X\}
  \] 
  is submodular.
:::