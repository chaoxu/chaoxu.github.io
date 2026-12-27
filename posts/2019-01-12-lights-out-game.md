---
title: Lights out game on a grid
tags: algorithm, algebra
---

::: Problem
  Let $G$ be a graph, let $A$ be its ordinary adjacency matrix. Solve $(A+I)x=b$ over $\F_2$, or report that no solution exists.
:::

The problem is equivalent to the [lights out game](https://en.wikipedia.org/wiki/Lights_Out_%28game%29). Each vertex has state $0$ or $1$. Activate a vertex flips the state of itself and all its neighbors. Find a set of activation that turns all state into $0$.

Originally I thought this problem can be solved in $O(n^{\omega/2})$ when $G$ is planar graph on $n$ vertices by [nested dissection](https://en.wikipedia.org/wiki/Nested_dissection). However, only recently I found out the matrix must be non-singular [@alon_matrix_2013]. That nonsingularity guarantee does not cover all Lights Out instances. In particular, even a grid can have singular $A+I$, for example the $2\times 3$ grid. 

If the graph is a $n\times n$ grid, then solving the linear system takes $O(n^6)$ time. Recently, I saw an $O(n^3)$ time solution. The solution by Zheng Wang and can be seen [here](https://zhuanlan.zhihu.com/p/53646257)(in Chinese). Here I gave my interpretation of the algorithm. 

# The algorithm

Given a $n\times n$ grid graph. Let $v_{i,j}$ be the node on the $i$th row and $j$th column. Let $b_{i,j}$ be the state of the vertex $v_{i,j}$ in the input. Each state is in $\F_2$. If we activates a node, the state of the node and its neighbors change by $1$. The set of activated node is called the activation set. 

We are interested in finding an activation set $S$, such the state of all nodes after activate $S$ is $0$.

Let $S$ be a activation set, and $S_1\subseteq S$ to be the activation set of the first row. 

::: Theorem
  Given $S_1$, there is at most one solution extending it. We can construct it or report failure in $O(n^2)$ time.
:::
::: Proof
  Indeed, consider we've applied the activation to the nodes in $S_1$. For any vertex in row $1$. If it $0$, then the remaining neighbor (on the second row) cannot be activated. If it is $1$, then the remaining neighbor has to be activated. This allows us to compute the activation pattern for the second row. We can apply induction to obtain the activation pattern for each row is determined by the previous row.
:::

Naively, by the above theorem, we can obtain a $O(2^n n^2)$ time algorithm by trying all possible $S_1$ until we find one that works. 

Wang realized the proof of the theorem actually allows us to solve for $S_1$ directly. In the beginning, we don't know what $S_1$ should be, but we do know its relations with $S$. The high level idea is a $3$ step process.

 1. Express the activation state of $v_{i,j}$ as an affine function of all first-row press variables $z_1,\ldots,z_n$. This allows us to express $S$ parametrized by $S_1$. 
 2. Solve for a $S_1$ by setting up a system of linear equations by requiring the last row of lights to finish off. 
 3. Using $S_1$ to obtain $S$.

Formally, we create formal variables $Z=\set{z_1,\ldots,z_n}$. Here $z_i$ is an indicator variable that represents if $v_{1,i}\in S_1$. Let $D[i,j]$ be an affine function of $Z$, such that it evaluates to $1$ if $v_{i,j}\in S$ and $0$ otherwise.

We compute $D[i,j]$ through dynamic programming. First, set $D[1,j] = z_j$ for all $j$, and set $D[0,j]=D[i,0]=D[i,n+1]=0$. For $1\le i,j\le n$, set $D[i+1,j]=b_{i,j}+D[i-1,j]+D[i,j-1]+D[i,j]+D[i,j+1]$ over $\F_2$. We can compute $D[i,j]$ in $O(n)$ time. Computing all $D[i,j]$ for $i\geq 2$ takes $O(n^3)$ time.

At this point, we have expressed if $v_{i,j}\in S$ through an affine function of $Z$. How do we find a $S_1$ that works? The idea is to consider the linear relations defined by $D[n+1,1], \ldots, D[n+1,n]$. We can see it is of the following form.

\[
\begin{aligned}
D[n+1,1] &= C_{1,1} z_1+\ldots +C_{1,n} z_{n} + u_{1}\\
D[n+1,2] &= C_{2,1} z_1+\ldots +C_{2,n} z_{n} + u_{2}\\
 \vdots &\qquad  \vdots\\
D[n+1,n] &= C_{n,1} z_1+\ldots + C_{n,n} z_n + u_{n}.
\end{aligned}
\]

The entries $D[n+1,j]$ are the residual states of row $n$. There is no next row to press, so all must vanish. If $Cz=u$ is inconsistent, no solution exists. Otherwise choose any solution $z$, which gives $S_1$. Note $C$ is just a $n\times n$ matrix, solving the equation takes $O(n^3)$ time. Now, we use the theorem again to find the entire activation set $S$ through $S_1$ in $O(n^2)$ time. 

Building the table $D$ takes $O(n^3)$ time, solving $Cz=u$ also takes $O(n^3)$ time, compute $S$ from $S_1$ takes $O(n^2)$ time. The total running time is $O(n^3)$. 

Why is this algorithm correct? Once the first row is fixed, the equation at each light in row $i<n$ determines the press immediately below it. These forced presses satisfy rows $1,\ldots,n-1$. The remaining equations are exactly $Cz=u$. Thus every solution arises from this system and every solution of the system works.

# Remarks

One can see this is similar to the [light chasing technique](https://en.wikipedia.org/wiki/Lights_Out_%28game%29#Light_chasing). There is no need to access a precomputed lookup table, since we compute the correct first row on the fly.

One can generalize this further. We can obtain $O(m^2n)$ running time for a $m\times n$ grid, where $m\leq n$.
Also, there is no reason we have to work in $\F_2$, any field is fine. 

::: Theorem
  Let $G$ be a $m\times n$ grid and $A$ be a matrix whose off-diagonal entries satisfy $A_{uv}\ne 0$ exactly when $uv\in E(G)$ for $u\ne v$, with arbitrary diagonal. Finding $Ax=b$ can be done in $O(m^2n)$ time. 
:::

How can this be generalized to other graphs? 

Turns out this is related to the zero forcing set [@aim2008]. Consider the vertices are colored black and white. If a black vertex has only a single white neighbor, color the white neighbor black. If eventually all vertices become black, then we say the set of black vertices in the beginning is a *zero forcing set*. The *zero forcing number* of $G$ is the size of the smallest zero forcing set of $G$. 

::: Theorem
  Let $G$ be a graph with $m$ edges and $A$ be a matrix whose off-diagonal entries satisfy $A_{uv}\ne 0$ exactly when $uv\in E(G)$ for $u\ne v$, with arbitrary diagonal. If we are given a zero forcing set of size $k$. Finding $Ax=b$ can be done in $O(km+k^\omega)$ time.
:::

[Jianbo Wang](https://wangchienbo.github.io/), Siyun Zhou and I [wrote up a paper](https://chaoxu.prof/files/papers/zeroforcing.pdf) on this. We also improved the running time for solving the $n\times n$ grid lights out game to $O(n^\omega\log n)$.

Unfortunately, minimum (weighted) zero forcing set is NP-hard to find [@AazamiAshkan2008]. It is also very large for simple graphs. Some caterpillars have zero forcing number $\Omega(n)$.

Is this a new viable algorithm for solving system of linear equations? 

The zero forcing number is at least the pathwidth [@AazamiAshkan2008], which is in turn at least the treewidth, which implies there are good separators. This should mean nested dissection is better than this zero forcing number algorithm for non-singular matrices.
