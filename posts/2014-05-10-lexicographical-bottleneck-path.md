---
title: Lexicographic Bottleneck Shortest Path in Undirected Graphs
tags: algorithm
---

# Lexicographic Bottleneck Ordering

Let $X$ be a totally ordered set. Let $l(S)$ be the increasing sorted sequence of all the elements in $S$, where $S$ is a finite subset of $X$. We can induce an total ordering on the finite subsets of $X$.

::: Definition
  $S\preccurlyeq T$ for finite $S,T\subset X$ if $l(S)\leq l(T)$ in lexicographic ordering. $\preccurlyeq$ is called the lexicographic bottleneck ordering.
:::
::: Lemma
  If $A,B$ are nonempty, $\min A=\min B$ and $A\preccurlyeq B$, then $A\setminus\{\min A\}\preccurlyeq B\setminus\{\min B\}$.
:::
::: {.Theorem #thm:prec}
  Suppose $A\cap B=A'\cap B'=\emptyset$, $A\preccurlyeq A'$ and $B\preccurlyeq B'$. Suppose neither list in either comparison is a proper prefix of the other. Then $A\cup B\preccurlyeq A'\cup B'$.
:::
::: Proof
  In each unequal pair the smallest element of its symmetric difference belongs to the left set. Take the smaller of these first differences, ignoring equal pairs. At all smaller elements membership agrees in both comparisons. At the chosen element the left multiplicity strictly exceeds the right one. Disjointness makes both multiplicities at most one. The right union has a larger element from the unequal pair, so the left union is lexicographically smaller. If both pairs are equal the result is immediate.
:::

The theorem intuitively tells us how to partition a set into smaller sets.

# Lexicographic Bottleneck Path

Given a undirected graph $G=(V,E)$, and an ordering of the edges $e_1,\ldots,e_m$. Let $w(e_i)=i$.

::: {.Problem title="Bottleneck Shortest Path"}  
  Find a $st$-path that maximizes the minimum edge weight on the path. 
:::
Any $st$-path that maximizes the minimum edge weight over all $st$-paths is a $st$-bottleneck shortest path(BSP). We are interested in a more general version of this problem. Find a path from $s$ to $t$ that is maximum with respect to the lexicographic bottleneck ordering $\preccurlyeq$ of the path. 

::: {.Problem title="Lexicographic Bottleneck Shortest Path"}
  Find a $st$-path $P$ such that $P'\preccurlyeq P$ for all $st$-path $P'$.
:::
The unique $st$-path that is maximum in lexicographic bottleneck order among all $st$-paths is called the $st$-lexicographic bottleneck shortest path(LBSP). 

In order to find a BSP, we can first compute the maximum spanning tree $T$ of $G$, as show in Lemma 4.1 of [@vertexbottle].

::: Theorem
  If $T$ is a maximum spanning tree of $G$(under the weight $w$), then the unique $st$-path in $T$ is a $st$-BSP in $G$.
:::
It's interesting this theorem actually extends to LBSP.

::: Theorem
  If $T$ is a maximum spanning tree of $G$(under the weight $w$), then the unique $st$-path in $T$ is the $st$-LBSP in $G$.
::: 
Before proving the theorem, we consider a useful lemma.

::: Lemma
  $P$ is a $st$-BSP with bottleneck edge $xy$. If removing edge $xy$ result a $sx$-LBSP and $yt$-LBSP, then $P$ is a $st$-LBSP.
:::
::: Proof
  Every optimal path uses $xy$, the unique edge of the optimal bottleneck weight. In the graph of strictly heavier edges, $s,x$ lie in one component and $y,t$ in another, since otherwise the bottleneck improves. Hence every optimal path uses $xy$ in this direction. Two simple paths with the same endpoints cannot properly contain one another as edge sets. Apply [@thm:prec] to the two pieces on opposite sides and prepend the common bottleneck.
:::

::: {.Proof title="Theorem 7"}
  We prove by induction on the distance between the two vertices on the maximum spanning tree $T$.

  **Base Case:** For distance zero take the empty path. If the length of a $uv$ on $T$ is $1$, then the edge $uv$ is a BSP, and also a LBSP.
  
  **Inductive Step:** Consider two vertices $s$ and $t$. The tree induces a $st$-BSP with bottleneck edge $xy$. By the inductive hypothesis, removing $xy$ result a $sx$-LBSP and $yt$-LBSP in $G$. The previous lemma demonstrates that $st$-BSP in $T$ is a $st$-LBSP in $G$.
:::