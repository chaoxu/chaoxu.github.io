---
title: Selection in a sorted matrix
tags: Algorithm
---

A matrix is sorted if every row and column is non-decreasing. 

A common interview problem asks for the $k$th smallest number in a sorted matrix, and usually people give an $O(k\log k)$ algorithm. Wlog we can assume all the numbers in the matrix are distinct, as we can always break the ties by factoring in the position of the number in the matrix.

There is a $O(k)$ time solution. In fact, $O(\min(k, m))$ if it's a $n\times m$ matrix and $n\leq m$.

I'm frustrated that there isn't a good description of such an algorithm. The most common reference people provide is [@Mirzaian198513]. However there are a few downsides of that paper. It only works when $n=m$ and it is still a bit complicated. So here I will give a short description to a modified version of the algorithm.

One can see the idea closely resemble what happens in fractional cascading, we basically squeeze the unknown values between known values, so we don't have to look at most of the unknown values.

First, we assume the matrix we care about is a $n\times m$ matrix $A$. Both $n$ and $m$ are power of $2$ and $n\leq m$. 

Let $A_o$ be the matrix obtained by keeping columns $1,3,5,\ldots$.

In [@Mirzaian198513], they used $A_{o,o}$, which is defined as only retain positions with odd coordinates, but I found it nicer to consider things by only stripping one coordinate. In particular, it gave a much nicer proof for the following result. 


::: Definition
  $r(a,A)$ is the number of elements in matrix $A$ smaller or equal to $a$.
:::
::: Theorem
  Let $A$ be a sorted $n\times m$ matrix, then $2r(a,A_o)-n \leq r(a,A)\leq 2r(a,A_o)$.
:::
::: Proof
  For any fixed $i$, let $f(i)$ be the number of entries in row $i$ at most $a$, zero if none (breaking ties by row then column). Then $r(a,A)=\sum_{i=1}^n f(i)$ and row $i$ contributes $\lceil f(i)/2 \rceil$ to $r(a,A_o)$, giving $2r(a,A_o)-n\le r(a,A)\le 2r(a,A_o)$.
:::

To select ranks $p\le q$ (initially both $k$), transpose if necessary so $n\le m$. For one row use indexing. Select ranks $l=\lfloor p/2\rfloor$ and $h=\lceil(q+n)/2\rceil$ together in $A_o$, using $-\infty$ for rank zero and $+\infty$ above the sample size. Call the results $a,b$. Then $r(a,A)\le p$ and $r(b,A)\ge q$. Two staircase scans count entries below $a$ and at most $b$ in every row in $O(n+m)$ time. Collect the intervening row segments and select both adjusted ranks after subtracting the total below $a$.

There are at most $2(h-l+1)+n$ candidates. The next rank gap is at most $(q-p)/2+n/2+1$ when requested ranks are clamped to the sample range for recursion and the sentinels substituted afterward. The sum of the gaps is bounded by a constant times the sum of the dimensions, since each gap contributes at most half to the next one. Halving the longer dimension, rounded up, halves the maximum up to rounding every two levels. The total time is $O(m)$. Restrict first to the upper-left $\min(n,k)\times\min(m,k)$ submatrix, since every excluded entry has at least $k$ predecessors.

A Haskell implementation here, it requires a linear time rank selection algorithm `selectRank`.

<script src="https://gist.github.com/chaoxu/81ab728730e6a65524cc4262c9dd0e80.js?file=MatrixRankSelection.hs"></script>

Note a slightly faster algorithm also exists when $n$ and $m$ are very different. It was shown selecting the $k$th element can be done in $O(n\log(2m/n))$ time [@FredericksonJ84].
