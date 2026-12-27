---
title: Network Transformations and Applications
tags: Algorithm
---

There are so many variations of what minimum cost flow means. Sometimes an algorithm might state it only works if the costs are all positive. Here are some of the transforms, many are just from section 2.4 of [@Ahuja:1993:NFT:137406].

In the most general formulation of the minimum cost flow problem

1. Each vertex has a balance constraint.
2. Each edge has lower bound(demand) and upper bound(capacity).

A flow is feasible if it's within lower bound and upper bound and balance constraint must be satisfied at all vertices. 

Min-cost flow problem finds the flow with minimum cost. Min-cost circulation is the min-cost flow problem with all balance $0$. Min-cost transshipment is the min-cost flow problem with no edge capacities. (But there is a lower bound of $0$ on all edges).

# Remove all balance
This shows min-cost flow is equivalent to min-cost circulation. A common way to remove balance is add an new vertex $s$. For each vertex $v$ with balance $b_v$, for $b_v>0$ add $sv$ fixed at $b_v$, and for $b_v<0$ add $vs$ fixed at $-b_v$, all at zero cost (requiring total balance zero).

However, this might make the graph no longer have certain structural properties. For example, the graph might no longer be planar. 

One way to do this is solve two problems. Remove lower bounds first. Work separately in each weak component, rejecting a nonzero total balance. Route the balances on an undirected spanning tree, using a new arc in the direction required by each subtree imbalance. Give each new arc capacity equal to its required flow and saturate it. All original flows start at zero. In the residual network find a circulation minimizing lexicographically the final total artificial flow and then the original cost. A positive first optimum means infeasibility. Otherwise apply the residual changes and discard the artificial arcs. This idea was first used for max flow problem with balance constraints in [@Miller:1995:FPG:214022.214026].

# Remove upper and lower bounds
This shows min-cost flow is equivalent to min-cost transshipment problem.
All operations are local, therefore we establish the notation. There is an edge $st$ with lower bound $l$, upper bound $u$, cost $c$. $b_s$ and $b_t$ are the balances of $s$ and $t$, respectively. 

## Remove non-zero lower bound

The idea is we just send the flow of value $l$ along the edge! We transform so the new balance for $s$ is $b_s - l$, new balance for $t$ is $b_t+l$, and the new upper bound on the edge is $u-l$. Set the lower bound to zero, keep the unit cost $c$ and add the constant $cl$ to the recovered optimum. 

## Remove upper bounds
Here we assume $l=0$. If not, first remove the non-zero lower bound.
We create a new node $w$ with balance $-u$.
We remove the edge $st$, and split it into $sw$ and $tw$ instead. $sw$ has infinite capacity and cost $c$. $tw$ has infinite capacity and cost $0$. Finally, let the balance of $t$ be $b_t+u$.

The idea is instead of sending flow on $st$, now we send on $sw$. Because the balance is $-u$, we can't send more than $u$ unit of flow. To cover the remaining balance, some flow is sent from $t$ to $w$. 

# Applications

Let $C$ be a class of graphs. Let $Sub(C)=\{G| G\subset H, H\in C\}$ be the set of subgraphs of graphs in class $C$. First transform the instance, then embed the resulting graph in a member of $C$, accounting for the size and construction time. For a capacitated circulation solver allow the required parallel arcs and orientations, padding missing edges with zero capacity. For an uncapacitated transshipment solver the two inward arcs of each split edge must be supported, and zero-capacity padding is unavailable.

With a suitable size-preserving completion and a solver supporting the resulting circulation, this implies min-cost flow on general series-parallel graphs can be solved in $O(n\log n)$ time using the algorithm for min-cost circulation on $2$-terminal series-parallel graphs(Note the article solves the min-cost maximum flow problem, one can see it also works for min-cost circulation)[@Booth1993416]. As a corollary, one can solve min-cost flow problem on outerplanar graph in the same running time.

