---
title: Shooting balloons and problems on circular arcs
tags: Algorithm
---

The Fall 1999 [UIUC theory qual](https://sarielhp.org/research/algorithms/quals/) has a problem on shooting balloons. There are $n$ balloons (disks) on the plane, and you are standing at a given point. Find the minimum number rays to shoot so you can pop all the balloons. 

It reminds me of the interval version of the problem.

::: Problem
  There are $n$ interval on the real line, find minimum number of points on the line such that every interval contains at least one of the points.
:::

There is a common $O(n\log n)$ algorithm where the time is dominated by sorting. Pick the left most right end point of the uncovered intervals until all intervals are covered. 

Almost all interval related problem can be generalized to circular arcs. There are a certain set of problems on circular arcs that seems quite easy to solve. Wlog, assume no circular arc completely contain another. 

::: Problem
  There are $n$ arcs on the unit circle, find minimum number of points on the circle such that every arc contains at least one of the points.
:::

We can use $O(n\log n)$ time to sort. For closed arcs, try each clockwise end as a chosen point. Delete the arcs it hits, cut there and use the interval greedy algorithm on the remaining arcs. Keep the smallest result. With endpoints presorted, each trial takes linear time, giving $O(n^2)$ time in total.

For a maximum independent set try each arc as selected, discard all arcs meeting it, and solve interval scheduling on the remainder. Keep the largest result. See also [@HsuT91] for independent set, clique cover, and domination on circular-arc graphs.

For interval graphs, if it is hard to come up with a combinatorial algorithm, one based on LP might still work. The interval-versus-point incidence matrix with ordered point columns has consecutive ones in each row and is totally unimodular. For example, find a maximum weight independent set on a interval graph can be solved with dynamic programming, but what about finding a maximum weight set where we allow each arc to intersect at most $k$ times? [@WinklerZ03]

With arcs as rows and points in cyclic order as columns, the incidence matrix has circular ones and is nearly totally unimodular, which has nice properties like totally unimodular matrices. One particularly interesting problem is the following.
Given points on the circle and $0<\alpha<2\pi$, use as few colors as possible so that every closed arc of length $\alpha$ contains at most two points of each color. The problem was conjectured to be NP-hard, but one can devise a combinatorial algorithm using nearly totally unimodular formulation [@Gijswijt05].