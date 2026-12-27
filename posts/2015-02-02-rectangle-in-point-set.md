---
title: Rectangles in point set
tags: classical, algorithm, computational geometry, graph theory
---

::: Problem
  Given $n$ points in the plane $P$, find if any $4$ of them are the vertices of some axis-aligned rectangle.
:::
The idea is we guess the left vertical segment of the rectangle, and see what would be the right vertical segment. If we pick an left vertical line $l$, and then for each $(x,y)\in l\cap P$, we consider all the points with the same $y$ coordinate and to the right of $x$, and add a counter to the vertical lines that contains it. This can be done in linear time with respect to number of vertices with the same $y$ coordinate if one already builds a data structure beforehand. If any counter become $2$, then we are done. 

It is a $O(n^2)$ time algorithm, since the time it takes is at most $O(n)$ to guess each left vertical segment. One could, however analyze this algorithm better, and realize the time is actually $O(ln)$, where $l$ is the maximum number of points on a horizontal line. 
Indeed, we look at a horizontal line that contain $l$ points, and realize for each point on the horizontal line, we need to increment a counter at most $l$ times.  

We can also solve the problem in $O(t^2+n)$ time, where $t$ is the number of vertical lines. Note since we can stop as soon as a counter become $2$. The number of counter we will increase is at most $t^2$. Indeed, the counter depends only on two vertical lines. 

There is an $O(n^{3/2})$ algorithm [@vanKreveldD91], using this $O(n^2)$ algorithm as subroutine.

We consider the set of vertical lines that contains at least $2$ points. This give us two set of vertical lines, $S$ are the lines with at most $\sqrt{n}$ points and $L$ are the lines that contain more than $\sqrt{n}$ points.

There are 3 possibilities. There is a rectangle with two sides contained in $S$, or one side in $S$ one in $L$, or both in $L$.

For the first case, rotate the points on small columns by $90^\circ$ and use our $O(ln)$ algorithm, which gives us $O(n^{3/2})$ time.

For the second case, index large columns by height, listing the columns with a point at each height. For each small column reset the counts. For each of its points $(x,y)$ increment the count of every large column on the list for $y$. Return yes at count two. The running time is therefore $O(n^{3/2})$.

Once we are done with the first two case, consider remove all the points lying on the small lines. Now we only have large lines. Since there are at most $\sqrt{n}$ large lines, we can rotate the plane and run the algorithm again, but this time, we know all the lines are small.

As noted in [@AlonYZ97], rectangle finding problem can be reduced to finding a $C_4$ in a bipartite graph. The vertices are $X=\set{x|(x,y)\in P}$ and $Y=\set{y|(x,y)\in P}$, and the edges are $P$. So this is a nice interaction with graph theory.
In the same article, some stronger bounds were established. First, if the graph have [degeneracy](https://en.wikipedia.org/wiki/Degeneracy_(graph_theory)) $d$, the running is $O(md)$. They used the fact and lead to finding a $C_4$ takes $O(m^{4/3})$ time [@AlonYZ97]. 

We briefly mention how this is done.

First, it is known that if $m \geq c n^{3/2}$ (for a sufficiently large constant $c$, where $n,m$ count graph vertices and edges), then there exists a $C_4$. 
If $d<4m^{1/3}$ use the $O(md)$ algorithm. Otherwise extract a minimum-degree-$d$ core by peeling. Its order $N$ is at most $2m/d$. From one vertex enumerate two-edge walks without immediate backtracking. Two ending at the same vertex give a $C_4$. There are at least $d(d-1)>N-1$ such walks.


