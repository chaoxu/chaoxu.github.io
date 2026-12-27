---
title: Reducing edge connectivity to vertex connectivity with small increase in edges
tags: connectivity
---

::: Problem
  Let $G=(V,E)$ be a graph, we are interested in finding a graph $G'=(V',E')$, such that $G$ is a minor of $G'$. We want a partition $P=\{P_v : v\in V\}$ of $V'$ and a representative $h_v$ in each part $P_v$ such that $\kappa_{G'}(h_u,h_v) = \lambda_{G}(u,v)$ for all distinct $u,v\in V$.
:::

Although there is rarely a reason to reduce edge connectivity computation to vertex connectivity computation, because vertex connectivity is much harder in almost every way. It is still a interesting exercise.

The naive method: For each vertex $v$, expand it into a clique of size $\deg(v)$ (giving isolated vertices singleton parts), and find a bijective label between new vertex in the clique with the edges incident to $v$. Connect all the vertices with the same label. For simple graphs, the number of edges in $G'$ is $m+\sum_v\binom{\deg(v)}{2}\le m+(n-1)m=nm$.

There is another way with the edge blow up to be $O(nm)$ [@Galil:1991:REC:122413.122416].

However, we want to blow up the number of edges by at most $O(m)$.

::: Definition
  A $n$-connector is a graph with two disjoint set of vertices $I$ (inputs) and $O$ (outputs) such that $|I|=|O|=n$, and for any bijection $f:I\to O$, there exist vertex disjoint paths connecting $v$ and $f(v)$ simultaneously.
:::
A prescribed-pair connector needs at least $\log_2(n!)$ edges. A linear-size superconcentrator connects equal-sized input and output subsets with a freely chosen pairing [@BLTJ:BLTJ2972].

$n$-connector seems to be what we need here, but it forces us to have input and output vertices. Thus we can define the following.

::: Definition
  A $n$-symmetric-connector is a graph with a set of $n$ vertices $T$, such that for any $f$ a bijection between two disjoint subsets of $T$, there exist vertex disjoint paths connecting $v$ and $f(v)$ simultaneously.
:::

Let $G$ be an $n$-connector with inputs $I$ and outputs $O$; we construct an $n$-symmetric-connector by identifying each input with the output of the same index. To route a prescribed bijection between disjoint terminal subsets, extend it to a full permutation before identification and keep only the desired paths.

To achieve the representative connectivity guarantee with $O(m)$ edges, we use superconcentrators instead. For each vertex $v$ of degree $d>0$ use a $d$-superconcentrator, forgetting directions after construction. Give each incidence a distinct port adjacent to its corresponding input and output and to a new hub $h_v$. Delete internal components with no terminals. For each original edge join its two ports. Isolates get single hubs. Each part is connected, so contracting the parts gives $G$ and the construction uses $O(m)$ edges.

Orient a maximum family of edge-disjoint $u$–$v$ paths from $u$ to $v$. At an intermediate vertex route the used incoming ports to the used outgoing ports by any disjoint pairing. The ports are distinct. Attach the initial and final ports to their hubs. Following the pairings gives internally disjoint hub paths and possibly disposable cycles. Conversely, internally disjoint hub paths use distinct interpart edges since those edges have port endpoints. Contract the parts and erase cycles to obtain edge-disjoint paths.

