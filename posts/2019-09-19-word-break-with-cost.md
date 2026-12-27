---
title: Word break with cost
tags: Algorithm
---


::: Problem

  Given a finite set of nonempty strings $W$, a cost function $c:W\to \R$ and a string $s$.
  Find elements $w_1,\ldots,w_k\in W$ such that $s=w_1\ldots w_k$, and $\sum_{i=1}^k c(w_i)$ is minimized.

:::

This problem is a generalization of the [word break](https://leetcode.com/problems/word-break/) problem on leetcode. Many algorithms you see online assumes that each string in $W$ has constant length, checking the hash table takes $O(1)$ time, and obtains an $O(n^2)$ time algorithm. It is not as easy if the strings can have arbitrary length. Here we show an algorithm that considers the strings in $W$ have arbitrary length.

Assume the input $s$ has length $n$. Consider the following graph $G=(V,E)$, where $V=\set{0,\ldots,n}$, and there is an edge from $i$ and $j$, if $s[i+1..j]=w\in W$, the label of the edge $(i,j)$ is the string $w$, and the cost is $c(w)$. Let $L$ be total length of the input, namely $\sum_{w\in W} |w| + |s|$.
Let $z$ be number of substrings in $s$ matches some element in $W$. The graph has $z$ edges. Note $z=O(n\sqrt{L})$. Indeed, the sum of the length of the labels of all outgoing edges cannot be more than $L$, and the length of each label is different. Hence each vertex can have at most $O(\sqrt{L})$ outgoing edges. The graph is a DAG, so we can find the shortest path from $0$ to $n$ in $O(n+z)$ time. 
This shows if we can compute the graph in $O(z+L)$ time, then we solve the problem in $O(z+L)$ time.

We can build an Aho–Corasick automaton for $W$ in $O(L)$ time. It can be used to find all substrings of $s$ that matches something in $W$ by traversing the automaton once. With constant-time transitions and output links the scan takes $O(n+z)$ time. Hence building the graph takes $O(z+L)$ time.
$z$ is clearly no more than $nm$, where $m=|W|$.

If we only want to know if there exists a solution, then there is a $\tilde{O}(nL^{1/3}+L)$ time algorithm [@BringmannGL17]. The algorithm is close to optimal assuming the algorithm is combinatorial and the alphabet can be arbitrarily large. Chan and He [@ChanH20] showed that if $c(w)=1$ for every word, the minimum number of words can be found in $\tilde{O}(nL^{1/3}+L)$ time.