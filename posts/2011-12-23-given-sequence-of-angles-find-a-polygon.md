---
title: Given sequence of angles, find a polygon
tags: computational geometry
---

::: Problem
  Find a polygon $p_1\ldots p_n$, such that the angle at vertex $p_i$ is $\alpha_i$.
:::

Define $p_{n+1} = p_1$ for a polygon $p_1\ldots p_n$.
If one considers a polygon's sides as vectors, then the ordered edge vectors have positive lengths and sum to zero.

Choose the traversal orientation and signed turns consistently, including the closing turn. For counterclockwise interior angles use turn $\pi-\alpha_i$ at $p_i$ and check their sum is $2\pi$. Let $u_i$ be the unit vector with direction of $p_ip_{i+1}$, we have

\[
\sum_{i=1}^n c_iu_i = 0
\]

$c_i>0$ for all $i$. $u_i$ can be computed from $\alpha_i$ trivially. We assume we have normalized the polygon by rotate it, so $u_1=(0,1)$. Once we find a set of $c_i$, then we determine a solution to the problem. The construction produces a closed polygonal chain. For a simple polygon one must also ensure simplicity. $(c_1,\ldots,c_n)$ is in the intersection of the solutions of two set of linear systems. One might first calculate the solution to the linear systems individually, then take the intersection, and pick a point where all coordinates are positive.

This is not easy to code, and it take $O(n^3)$ time to just solve the linear system. A better and faster solution exploits the fact we are operating in a small dimension.

Observe that a polygon lies on a plane, a 2D space, we might think we can arbitrarily put down the length of $n-1$ vectors, and calculate the last one from it. It is not true, the $c_i>0$ condition shows $\set{c_1u_1+c_2u_2|c_1,c_2>0}$ does not contain the origin unless $u_1=-u_2$.

If we can find $u_1,u_2,u_3$, such that the convex hull of them contains the origin (here the convex hull means the open polygon contained inside), then clearly we can use $u_1,u_2,u_3$ to span the entire plane. The span here is defined as all the values can be obtained from conical combination. This inspires the following algorithm:

Find $u_x,u_y,u_z$ that spans the entire plane by checking if the convex hull contains $(0,0)$. Assign positive lengths outside the triple. Solve for any real coefficients of the triple canceling their sum. Add a sufficiently large multiple of a positive dependence of the triple.

For noncollinear directions, we can find a solution (or rule out closure) in $O(n)$ time:

Fix a direction $u$. If $-u$ is absent, take the circular predecessor and successor of $-u$ among distinct directions by one scan. If the gap containing $-u$ is at least $\pi$, all directions lie in a closed semicircle and some lie in its interior, ruling out positive closure by projection. Otherwise these neighbors and $u$ form a triangle containing zero strictly inside, since $-u$ lies strictly in the neighbors' positive cone.

If $-u$ occurs, find directions on both open sides of the line through $u$. If only one side occurs, projection rules out closure. If both occur, assign length $1$ to every occurrence, increase a length on the deficient side until the transverse sum vanishes, then increase the length at $u$ or $-u$ to cancel the remaining axial sum. In the special case of two distinct antipodal pairs $\{u,-u,v,-v\}$ with $u,v$ independent, give each occurrence of direction $d$ length $1/N_d$, where $N_d$ is its multiplicity. If all directions are collinear, closure requires both signs and gives only a degenerate chain. 