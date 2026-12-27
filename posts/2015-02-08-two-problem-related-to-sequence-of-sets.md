---
title: Two problem related to sequence of sets
tags: algorithm
---

::: Problem
  Given a sequence of sets $S_1,\ldots,S_n$ with a total of $m$ elements. Partition $[n]$, such that $i,j$ are in the same class if and only if $S_i=S_j$.
:::
Solve the problem by building a trie over the lexicographic ordering of the elements in the set. Assume the elements have integer labels in $[n]$ and that sets are supplied in sorted order; it has running time $O(n+m\log n)$. One can get better running time using integer data structures, say $O(n+m\log \log n)$ using van Emde Boas tree (accounting for dictionary initialization and space).

$O(n+m)$ time is actually possible. For each $k$, we build the set $H_k = \set{j | k\in S_j}$ (as a list). We define equivalent relation $\equiv_k$ as $i\equiv_k j$ if $S_i\cap [k] =S_j\cap [k]$. If we have equivalent class of $\equiv_k$, we can obtain the equivalent class of $\equiv_{k+1}$ in $O(1+|H_{k+1}|)$ time. Starting from one class at $k=0$, partition refinement takes $O(n+m)$ time for labels in $[n]$.

::: Problem
  Given a sequence of sets $S_1,\ldots,S_n$ containing a total of $m$ integers, and a integer $k$.
  Decide if there exists $i$ and $j$ such that $i\neq j$ and $|S_i\cap S_j|\geq k$.
:::
We assume the elements in the sets are in $[m]$. Let $S=\bigcup_{i=1}^n S_i$.

For $k\le 0$ return whether $n\ge 2$. For $k=1$ test in $O(n+m)$ time whether any element occurs in two sets.

For larger $k$, we shall compute $|S_i\cap S_j|$ for every pair $i<j$. To do this, we start with an all zero $n\times n$ matrix $C$. At the end of the algorithm, $C_{i,j} = |S_i\cap S_j|$ for all $i<j\in [n]$. For each element $x$, we find $E_x = \set{i|x\in S_i}$. This takes $O(m)$ time. We increment $C_{i,j}$ for all $i,j\in E_x$ with $i<j$. 
We claim this algorithm have running time $O(nm)$ (after removing empty sets in $O(n)$ time). Indeed, for each $x$, we spend $O(|E_x|^2)$ time in incrementing $C_{i,j}$ where $i,j\in E_x$ and $i<j$. Hence the running time is bounded by $\sum_{x\in S} |E_x|^2$. We know $\sum_{x\in S} |E_x|=m$ and $|E_x|\leq n$. We see the worst case is when $|E_x|=n$ and $|S|=m/n$. In that case, we have running time $O(\sum_{x\in S} n^2)=O(mn)$. 

Since we just want to find a pair $\set{i,j}$ where $|S_i\cap S_j|\geq k$. We can stop the algorithm as soon as $C_{i,j}\geq k$ for some $i<j$. This means we perform at most $(k-1)\binom{n}{2}+1$ increments, including the successful one.

Together, the running time become $O(n+\min(nm,k n^2+m))$.

For $k=2$. One can improve the running time when $n$ is large by reduce it to a problem similar to [finding rectangles](/posts/2015-02-02-rectangle-in-point-set.html) or finding a $C_4$ in the incidence graph. 
Let $n'$ be $|\bigcup_i S_i|$, we can obtain a more refined bound. 
Together, the final running time for $k=2$ is $O(n+\min\{m^{4/3}, dm, n^2+m, (n')^2+m\})$. Here $d$ is the [degeneracy](https://en.wikipedia.org/wiki/Degeneracy_(graph_theory)) of the incidence graph of the sets and the elements, which is bounded above by the maximum degree. 

Recently, [I had some result for $k=3$](https://chaoxu.prof/posts/2019-01-21-high-degree-low-degree-technique.html), where the running time improves to $O(m^{28/15})$. 