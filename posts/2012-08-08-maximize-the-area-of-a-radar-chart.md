---
title: Maximize the area of a radar chart
tags: math
---

People use [radar charts](http://en.wikipedia.org/wiki/Radar_chart) to present their ability in different skills. 

Like all self presentations, it need to make the person "look good". A chart with larger area looks better than the ones with less area. The remaining of the article take about how to find a radar chart with maximum area.

![Two Radar Charts](/files/radarchart.png)

In the image above, the left side has less area than the right. 

Given the sequence of data $(a_1,c_1),\ldots,(a_n,c_n)$, where $a_i$ is the value, a positive number, $c_i$ is a coordinate(in the image, the coordinates would be "combinatorics", "algorithms", etc.). How can we permute them, such that the data plotted on the radar chart is maximized? 

The area of any single section of the radar chart is $\frac{1}{2}ab\sin\theta$ (for $n\ge 3$), where $\theta = \frac{2\pi}{n}$, and $a,b$ are the value for two adjacent coordinates. The area of the entire shape is the sum.

Once we can maximize $\sum_{i=1}^n a_{\pi(i)} a_{\pi(i+1)}$, we are done.

::: Lemma
  If $x\ge a\ge c\ge 0$ and $x\ge b\ge d\ge 0$, then $ax+bx-ab\ge cx+dx-cd$.
:::
::: Proof
  The difference of the two sides is $(x-c)(x-d)-(x-a)(x-b)\ge 0$ since both nonnegative factors in the first product dominate the corresponding factors in the second.
:::
::: Theorem
  Let $a_1,\ldots,a_n$ be a sequence of positive numbers, such that $a_1 \leq \ldots \leq a_n$. 
  
  Let $\pi$ be the following:

  1. $\pi(n+1) = 1$.
  2. $\pi(1),\ldots,\pi(n) = 1, 3, \ldots, n-1, n, n-2, \ldots, 4, 2$ if $n$ is even
  3. $\pi(1),\ldots,\pi(n) = 1, 3, \ldots, n-2, n, n-1, \ldots, 4, 2$ if $n$ is odd.
  
  $\pi$ maximizes
  \[
  \sum_{i=1}^n a_{\pi(i)}a_{\pi(i+1)}
  \]
:::
::: Proof
  Proof by induction.
  
  *Base case:* Base case for $n=1,2$ are trivial.
  
  *Inductive Step:* Consider it is true for $n-1$, we want to show it is true for $n$.
  
  Delete $a_n$ from any cyclic order. The remaining score is at most the inductive optimum. Sort the two former neighbors as $c\ge d$. The lemma bounds the lost contribution by the gain from inserting $a_n$ between $a_{n-1}$ and $a_{n-2}$, which are adjacent in our inductive order.
:::

This implies a simple $O(n \log n)$ algorithm. Find the permutation that sort the input sequence by value, then composes it with permutation $\pi$.

Actually this problem is a special case of the TSP problem on a product matrix. A matrix is called a product matrix if $M_{i,j} = a_ib_j$ for vectors $(a_1,\ldots,a_n)$ and $(b_1,\ldots,b_n)$. It is solvable in polynomial time if $M$ is a symmetric matrix [@burkard1998].