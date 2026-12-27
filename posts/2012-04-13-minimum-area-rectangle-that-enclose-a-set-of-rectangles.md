---
title: Minimum area rectangle that enclose a set of rectangles
tags: computational complexity, NP
---

I was asked the following question by a friend who seeks an algorithm to the problem. I'm sure it is well studied but I can't find any relevant information:

::: Problem
  Translate the given axis-aligned rectangles, without rotations, so their interiors are disjoint. Minimize the area of an enclosing axis-aligned rectangle.
:::

The problem have this NP-Hard feel to it. Indeed, we reduce PARTITION to this problem.

Scale the positive integers $a_i$ by $8$ first, so $H=\frac{1}{2}\sum_i a_i$ is integral and $H>3$. Take height-one blocks of widths $a_1,\ldots,a_n,H$ and a block of height $3$ and width $1$. Their total area is $3(H+1)$. A partition gives two rows of width $H$, the extra block gives a third row and the barrier sits beside them.

Conversely, area $3(H+1)$ forces an exact tiling. The width is at least $H$, so the height is at most $3+3/H<4$ and at least $3$. A vertical line missing all vertical edges cuts a stack of integer heights, so the height is $3$. Hence the width is $H+1$. The barrier spans the height and the width-$H$ block forces it to one side. Every vertical section of the remaining strip away from edges has three unit intervals. The width-$H$ block fills one row and the other two rows give a partition.

I particularly liked this reduction so I posted it here. 