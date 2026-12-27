---
title: Pattern in Labeled Ordered Rooted Trees 
tags: algorithm
---

::: Problem
  Let $T$ be a rooted ordered labeled tree. Find all the vertices with at least two children whose rooted subtrees are all equal (vertices with fewer than two children can be output separately if desired).
:::
Let $T(v)$ to denote the subtree rooted at $v$. The two trees are equal if they have the same shape and the same label. 

# Reduce to a string problem

This problem is interesting because one solution can demonstrate the technique of linearize the ordered tree to a string, and apply string algorithms.

Use one token $\ell(v)$ for each label, disjoint from the parentheses. For the ordered children $u_1,\ldots,u_d$ of $v$ put $C(v)=B(u_1)\cdots B(u_d)$ and $B(v)=\texttt{(}\ell(v)C(v)\texttt{)}$. Encode $T$ by $s(T)=B(\mathrm{root})$. Matching parentheses recover each child and its label.

::: Theorem
  If $s(T)=s(T')$, then $T=T'$.
:::
A run in a string of length $N$ is a maximal interval of least period $p$ and length at least $2p$, meaning neither one-symbol extension has period $p$. Write its word as $a^q b$, where $a$ is the primitive block of length $p$, $q\ge 2$ and $b$ is a possibly empty proper prefix of $a$. The runs theorem states there are at most $O(N)$ runs, and all of them can be found in $O(N)$ time (assuming constant-size integer label tokens)[@Crochemore_computinglongest].

A vertex $v$ with $d\ge 2$ children is good exactly when $C(v)=B(u_1)^d$, which forms a maximal run in $s(T)$.

Store each nonempty child range's endpoints, its first block length and its child count, indexed by the start. For each run check exact range equality, period equal to the first block length and total length equal to $d$ times that length.

This allows us to solve the problem in $O(n)$ time.

Alternatively, there is a paper with a linear time algorithm to find all subtree repeats inside a tree[@subtreerepeat].
