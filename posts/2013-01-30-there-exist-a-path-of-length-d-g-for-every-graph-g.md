---
title: There exist a path of length $\lceil d(G)\rceil$ for every graph $G$
tags: graph theory
---
# Unweighted Graph
$G$ is a simple graph, then $d(G) = \frac{2e(G)}{|G|}$ be the average degree of a simple graph.

::: {.Lemma #lem:path}
  If $G$ is a connected graph, then it contain a path of length $\min(2\delta(G), |G|-1)$, where $\delta(G)$ is the minimum degree of $G$. 
:::

The above lemma is Exercise 1.7. in Graph Theory by Diestel.

::: {.Lemma #lem:densecomp}
  Every graph $G$ has a component $H$, such that $d(H)\geq d(G)$.
:::

::: Proof
  Fact: If $x_i\ge 0,\ y_i>0$ and $\frac{x_i}{y_i} < t$ for all $1\leq i\leq k$, then $\frac{\sum_{i=1}^k x_i}{\sum_{i=1}^k y_i} < t$. Assume the lemma is false, then consider all it's components $H_1,\ldots,H_k$, $d(H_i) = \frac{2e(H_i)}{|H_i|} < d(G)$, then $d(G) = \frac{\sum_{i=1}^k 2e(H_i)}{\sum_{i=1}^k |H_i|} < d(G)$, a contradiction.
:::

::: Theorem
  A simple graph $G$ must contain a path of length at least $d(G)$.
:::

::: Proof
  Proof by induction. It is true for graph with 1 vertex. Assume it is true for all graphs with $k$ vertices, $k < n$. Consider graph $G$ of $n$ vertices. If the graph has more than 1 component, then we use [@lem:densecomp] and show there exist a subgraph $H$ with strictly smaller number of vertices, such that $d(H)\geq d(G)$, and just apply the induction hypothesis.

  Otherwise, the graph is connected. If there exist a vertex $v$ with degree at most $\frac{1}{2}d(G)$, we can remove it, and $d(G-v) \geq d(G)$, then by inductive hypothesis, in $G-v$ there will be a path of length at least $d(G)$. If there is no such vertex. then we must have $\delta(G) > \frac{1}{2} d(G)$. By [@lem:path], we have it has a path of length $\min(2 \delta(G) ,|G|-1)$. $2\delta(G) \geq d(G)$ and $d(G)\leq |G|-1$, thus it contain a path of length at least $d(G)$.
:::

# Weighted Graph
Can we generalize this problem to weighted graphs?
$G=(V,E)$, $(G,w)$ is a weighted graph, where $w: E\to \mathbb{R}$. Define the average weighted degree of graph $G$ to be 
\[
d_w(G) = \frac{2\sum_{e\in E} w(e)}{|G|},
\]
and the minimum weighted degree (for a nonempty finite simple graph)
\[
\delta_w(G) = \min_{v\in V}\sum_{e\ni v} w(e).
\]
If $P$ is a path, then the weight of the path is $W(P) = \sum_{e\in P} w(e)$. What can we say about the path with maximum weight? 
It is easy to prove that there is a path of weight at least $\delta_w(G)$. 

::: Theorem
  For a weighted graph $(G,w)$, there exist a path of weight at least $\delta_w(G)$. 
:::

::: Proof
  Take a simple path $P=v_1,\ldots,v_n$ of maximum weight, allowing a path with one vertex. Let $i_1<\cdots<i_r$ be the indices of the neighbors of $v_n$ on $P$, and put $i_{r+1}=n$. Every edge from $v_n$ to a vertex outside $P$ has nonpositive weight, since we could append it. For each $h$, follow $P$ to $v_{i_h}$, jump to $v_n$, then follow $P$ backwards to $v_{i_{h+1}}$. By maximality, $w(v_{i_h}v_n)\le\sum_{j=i_h}^{i_{h+1}-1}w(v_jv_{j+1})$. These segments partition a suffix of $P$. Its weight is at most $W(P)$ by maximality. Thus $\delta_w(G)\le\deg_w(v_n)\le\sum_h w(v_{i_h}v_n)\le W(P)$. For $r=0$ use the empty sum and $W(P)\ge 0$.
:::

However, we want something stronger, say instead of $\delta_w(G)$, can it be $d_w(G)$? I have a proof but it uses a difficult lemma.

::: Definition
  A *perfect path double cover* (PPDC) for graph $G$ is a multiset of paths, counting endpoint incidences with multiplicity, such that every edge is covered exactly two times, and every vertex is the end point of exactly two of the paths. 
:::

Note a PPDC for a graph with $n$ vertices is a multiset of $n$ paths (adding one trivial path per isolated vertex, with two endpoint incidences there).

::: Lemma
  Every simple graph has a perfect path double cover.
:::

The lemma is proven by [Hao Li in 1990](http://onlinelibrary.wiley.com/doi/10.1002/jgt.3190140604/abstract). 

Now we conclude with the theorem that eats up all the above special cases.

::: Theorem
  For a weighted graph $(G,w)$, there exist a path of weight at least $d_w(G)$. 
:::

::: Proof
  Consider a PPDC of $G$ with $n$ paths $p_1,\ldots,p_n$. $\sum_{i=1}^n W(p_i)=2\sum_{e\in E}w(e)=nd_w(G)$, so by the pigeonhole principle at least one path has weight at least $d_w(G)$.
:::

I wonder if there is a simpler proof of the fact, so no high machinery like PPDC are involved. 

All these results are of course, already known. Frieze, McDiarmid and Reed have solved it in 1992. It is a 10 page proof, and thanks to Charalampos who provided it in the comment. The proof for PPDC only used 2 pages, so this would be an easier proof. 

How do we find such a path? PPDC can be computed in $O(m\Delta(G))$ time, so we actually have a polynomial time algorithm for this.

This give us a fun problem.

::: Problem
  Prove that for every weighted multigraph with no self loop, if it has $M$ edges and the largest set pairwise non-parallel edges has $m$ edges, then there exist a path of weight at least $\frac{d_w(G)}{M-m+1}$.
:::