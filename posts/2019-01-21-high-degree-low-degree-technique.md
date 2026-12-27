---
title: The high-degree low-degree technique and arboricity 
tags: algorithm, graph
---

In this piece we demonstrate the high-degree low-degree technique in graphs. Often, we obtain running times that depends on the individual degrees of the vertices. If the graph has only low degree vertices, then a faster algorithm exists. For graph with only large degrees, then it is dense, and can often be handled in another way.

We will also use the information of [arboricity](https://en.wikipedia.org/wiki/Arboricity). 
Mainly, there are a few useful statements. 

::: Theorem
For a graph $G=(V,E)$ with arboricity $\alpha$, we have 
\[
    \sum_{uv\in E} \min(\deg(u),\deg(v)) \leq 2\alpha m
\]
:::

Often, using the arboricity, we can obtain the same complexity algorithm without high-degree low-degree technique. Note the arboricity is $O(\sqrt{m})$. The application of arboricity are from [@ChibaN85].

Some of the algorithms described can be speedup by using matrix multiplication, or faster combinatorial boolean matrix multiplication. We avoid them for simplicity of exposition. 

# Dominating set with few edges

The set cover problem, given $\mathcal{S} = \set{S_1,\ldots,S_n}$ are $n$ set contains a total of $m$ elements. $U=\bigcup_{S\in \mathcal{S}} S$ is the universe, with size $u$.

::: Theorem
Suppose $u=|U|\ge 1$, $0<\e\le 1$ and there is a probability distribution $D$ over $\mathcal{S}$, such that for each $x\in U$, the probability a random set $S$ covers $x$ is at least $\e$. There exists a set cover of size at most $\max\{1,\lceil\ln(u)/\e\rceil\}$.
:::

::: Proof
There exists a set that covers at least $\e |U'|$ for any $U' \subset U$. Therefore each greedy iteration decrease the size of uncovered universe by an $\e$ fraction. The expected coverage of the uncovered set $U'$ is at least $\e|U'|$, so greedy leaves at most $u(1-\e)^t$ elements after $t$ steps. For the stated positive $t$ this is strictly below $u e^{-\e t}\le 1$.
:::

::: Theorem 
There is a dominating set incident to $O(n\sqrt{n\log n})$ edges.
:::
::: Proof
Fix a $\delta$. We repeatedly removing vertices with degree no more than $\delta$ from the graph, and add it into a set $D$. At most $n\delta$ distinct original edges are incident to the deleted vertices. Charge each such edge to its first deleted endpoint. Now the remaining vertices has degree at least $\delta$. 
Using the set cover theorem, and let the distribution to be the uniform distribution. If all elements are covered at least by $\e$ fraction of the set, then we obtain a set cover of size $O(\frac{\log u}{\e})$. Indeed, just let the sets $N(v)$ for each $v$, and we pick them uniformly. We set $\e=\delta/n$. Since the degree of each vertex is at least $\delta$, then there is a dominating set of size $O(\frac{n\log n}{\delta})$, and incident to $O(\frac{n^2\log n}{\delta})$ edges. Add the dominating set to $D$.
$D$ is a dominating set, and the number of edges incident to it is $O(n\delta +\frac{n^2\log n}{\delta})$, set $\delta=\sqrt{n\log n}$ and we obtain the desired result.
:::

One can show the above result is almost optimal, as there exists graphs where every dominating set incidents $\Omega(n^{3/2})$ edges. The same bound holds for weakly connected dominating set, that is a dominating set $D$ such that the edges incident to $D$ forms a connected graph. The stronger modification of this result was used in deciding the $4$-connectivity of a matroid [@Rajan87]. 

# Finding small subgraphs

## Finding a triangle

A _triangle_ is $3$ vertices pairwise adjacent to each other, another name for $K_3$.

::: Theorem
There is a $O(m\Delta)$ time algorithm to decide if the graph has a triangle, where $\Delta$ is the maximum degree.
::: 
::: Proof
Indeed, for each vertex $v$, we consider its neighbors, see if any is adjacent to each other. We then delete $v$. The algorithm takes $O(\sum_{v} \deg^2(v)) = O(m\Delta)$ time. 
:::

::: Theorem
There is a $O(n^3)$ time algorithm to decide if the graph has a triangle.
:::
::: Proof
The naive algorithm, for each $3$ vertices, we decide if it forms a triangle. 
:::

::: Theorem
There is a $O(m^{3/2})$ time algorithm to decide if the graph has a triangle. 
::: 
::: Proof
Let $t$ be a parameter we will find later. Apply the above algorithm by picking the vertex with the smallest degree, until the next vertex has degree at least $t$. It will use at most $O(mt)$ time. Now, for the remaining graph, if any vertices remain, the minimum degree is at least $t$. Note, there can be at most $2m/t$ vertices. We use the $O(n^3)$ time algorithm. The final running time is $O(mt+(m/t)^3)$. Set $t=\sqrt{m}$ and we are done. 
:::
::: {.Proof title="Alternative"}
We modify the algorithm a little. Order the vertices $v_1,\ldots,v_n$ by nonincreasing original degree $d$. At step $i$, mark the remaining neighbors of $v_i$ and scan the remaining neighbors of each such $u$ for a marked vertex, then delete $v_i$ from the adjacency lists. Letting $d_i$ and $N_i$ denote degrees and neighborhoods in the remaining graph, the running time is bounded by
\[
\sum_i\left(d_i(v_i)+\sum_{u\in N_i(v_i)}d_i(u)\right)
\le m+\sum_{uv\in E}\min\{d(u),d(v)\}=O(\alpha m).
\]
Because $\alpha=O(\sqrt{m})$, we have the running time $O(m^{3/2})$.
:::

## A motivating problem

Let $S_1,\ldots,S_n$ be sets with total of $m$ elements. How quickly can we find two distinct $i$ and $j$ such that $|S_i\cap S_j|\geq \ell$? This problem can be shown to be equivalent to finding a colored $K_{2,\ell}$ in a bipartite graph. That is, for input bipartite graph $G=(A,B,E)$. Find a $K_{2,\ell}$ where the side of two vertices has to be in $A$. 

## Finding a $C_4$ in bipartite graphs

This section we use technique that follows from [@AlonYZ97]. Although we are into finding $C_4$, but some theorems are more general for $K_{2,\ell}$, so we will state them too. Note finding a colored $K_{2,2}$ and finding a $K_{2,2}$ is the same problem due to symmetry. 

Let $v_1,\ldots,v_n$ be an ordering such that $\deg(v_i)\geq \deg(v_{i+1})$. There exists an algorithm that finds an ordering of vertices $v_1,\ldots,v_n$, and reports the nonempty $N_i(v_i)\cap N_i(v_j)$ for $j>i$, with empty intersections implicit. Here $N_i(v)$ is the set of neighbors of $v$ in $G[\set{v_i,\ldots,v_n}]$.
Here we show an algorithm solves the above problem when the arboricity is small. 

The algorithm is as follows [@ChibaN85]. Take $v_i$, and consider each neighbor $u\in N_i(v_i)$. Maintain a set $S_w$ for each vertex $w$ at distance $2$ from $v_i$. For each $w\in N_i(u)\setminus\{v_i\}$, insert $u$ into $S_w$. Reset only the touched lists after processing $v_i$. $S_w$ gives us $N_i(v_i)\cap N_i(w)$. We delete $v_i$ and keep going. It is known the algorithm takes $O(\alpha(G)m)$ time. This allows us to compute $C_4$ in the same time. Hence we directly obtain $O(m^{3/2})$ running time. However, we show something better is possible if we are not interested in finding all $C_4$, but find any $C_4$. We also need the following theorem.

::: Theorem
  One can check if there exists a $K_{2,\ell}$ in the bipartite graph $G=(A,B,E)$ in $O(\ell n^2)$ time.
:::

::: Theorem
  There is a $O(m^{4/3})$ time algorithm to find a $C_4$ in the graph.
:::
::: Proof
  For $m>0$ let $t=\lceil(4m)^{1/3}\rceil$. Peel vertices of degree less than $t$. If the graph empties, the removal order partitions its edges into at most $t-1$ forests by coloring outgoing edges distinctly at each tail. Run the low-arboricity algorithm on the **original** graph. Otherwise search the remaining graph with the quadratic algorithm. It has at most $2m/t$ vertices and must contain a square. The total time is $O(tm+(m/t)^2)=O(m^{4/3})$.
:::

## Finding a colored $K_{2,3}$ in bipartite graphs

For $\ell>2$, the first vertex can be on the side of size $\ell$. Deleting it can destroy the only copy before any intersection of size $\ell$ is recorded. We need another argument.

However, in order to solve the motivating problem. We need a colored $K_{2,\ell}$.

Let's consider a $K_{2,\ell}$ in $G$, and consider the first indexed vertex $v$. If $v\in A$, then we are done, as the algorithm will find it. If $v\in B$, then we will solve the problem in another way, which gives us some time improvement when $\ell=3$. 

For each $v_i$ in $B$, we consider $v_j\in B$ that has distance $2$ from $v_i$ and $j>i$. We consider the set of vertices $S_{i,j} = N_i(v_i)\cap N_i(v_j)$ (keeping separate pair indices even if two sets are equal). 
If there are two sets $S_{i,j}$ and $S_{a,b}$ has intersection size at least $2$, then we claim there exists a $K_{2,3}$ in $G$. Now, this becomes finding a $C_4$ in the input sets. The total size of the input sets are $O(\alpha(G)m)$. Hence we can use $O((\alpha(G)m)^{4/3})$ time to find a $C_4$. Hence this implies a $O((\alpha(G)m)^{4/3})$ time algorithm to find a $K_{2,3}$. 

Using the idea for finding $C_4$, we can mix the $((\alpha(G)m)^{4/3})$ time algorithm and the $O(n^2)$ time algorithm. Peel with $t=\lceil(4m)^{1/3}\rceil$ as above. If the core survives it contains two vertices of $A$ with three common neighbors. Otherwise run the intersection algorithm on the original graph, whose arboricity is below $t$. The time is $O((tm)^{4/3}+(m/t)^2)=O(m^{16/9})$.

::: Theorem
  There is a $O(m^{16/9})$ time algorithm for finding a colored $K_{2,3}$.
:::

I feel like a theorem in extremal graph theory might be useful, but I can't remember why [@Furedi96]. 

::: {.Theorem title="$K_{2,\ell}$-free theorem"}
  There exists a constant $c$, such that each $n$ vertex graph with $c n^{3/2} \ell^{1/2}$ edges contains a $K_{2,\ell}$.
:::