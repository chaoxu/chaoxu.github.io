---
title: Search in a sorted matrix with an oracle
tags: algorithm, data structure
---

Consider a infinite matrix $M$. Another way to think about it is a function $f:\N\to \N\to X$.
A matrix $M$ is sorted if $M_{i,j}\leq M_{i,j+1}$ and $M_{i,j}\leq M_{i+1,j}$.

::: Problem
Given a sorted matrix $M$, and an oracle that takes $\lambda$ returns if a value is $\lambda\le\lambda^*$ or $\lambda>\lambda^*$. Find the largest value no larger than $\lambda^*$, or report that none exists.
:::

Assuming there are exactly $k$ elements no larger than $\lambda^*$, and we know the smallest $n$ and $m$ such that $M_{i,j}>\lambda^*$ if $i>n$ or $j>m$. Also, let $t$ be the smallest number such that $M_{t,t}>\lambda^*$. One can see that $t\leq\min(n,m)+1$ and $k=O(\max(n,m)^2)$. 

Let's first consider the case when $n$ and $m$ is known and $n\leq m$. It is [Leetcode 240. Search a 2D Matrix II](https://leetcode.com/problems/search-a-2d-matrix-ii/). However, our problem is more general, because comparison with $\lambda^*$ can only be done through the oracle. 
Craig Gidney wrote about an [optimal algorithm](http://twistedoakstudios.com/blog/Post5365_searching-a-sorted-matrix-faster) with $O(n\log(2+m/n))$ running time, matrix access algorithm. 
However, the oracle access is too large. There are times where the oracle access is slow. For example, when using it as a subroutine for finding a [bottleneck $k$-link path](https://chaoxu.prof/posts/2019-01-31-bottleneck-k-link-path.html).
There is an algorithm with optimal running time and $O(\log(2+nm))$ oracle access. 

Let's consider a special case, where $n=m=2^i$ for some $i$. This case was shown in [@FredericksonZ17].
For each submatrix, the two vertices on the opposite diagonal indicates the largest and smallest element in the submatrix. Hence each matrix can be represented by two numbers, indicate the maximum and minimum. These numbers are called the representative of the matrix. The idea is we keep two numbers $\lambda_1$ and $\lambda_2$, initialized at $-\infty$ and $+\infty$, where $\lambda_1$ is the best qualifying entry seen and $\lambda_2$ is the smallest failing one. 
The algorithm keep partition the matrix into small matrices, updating $\lambda_1$ and $\lambda_2$, and discard matrices outside the range. 
We apply the following algorithm. Let $R$ consists of the multiset of representatives of the matrix, and $R'$ be the representatives that lie strictly inside $(\lambda_1,\lambda_2)$. We find $\lambda$, the median of $R'$. Test if $\lambda\le\lambda^*$. If so, record $\lambda$ as the lower endpoint $\lambda_1$; otherwise record it as the upper endpoint $\lambda_2$. This step is done twice (skipping a median test if no unresolved representatives remain, while still splitting blocks that straddle $(\lambda_1,\lambda_2)$). 
Now, we split the matrices with more than one element into $4$ equally sized matrices, and repeat the algorithm.
Recall at all times, the matrices that do not contain any element in $(\lambda_1,\lambda_2)$ are discarded. 

There is at most $O(\log n)$ iterations until there are no unresolved entries, hence at most $O(\log n)$ oracle calls; when no candidates remain, return the recorded lower entry $\lambda_1$ or report that none exists. The difficulty is to show that the overall time is only $O(n)$. Intuitively, in each iteration we quadruple the number of matrices, but we halve it by two calls to the oracle. Therefore in $\log n$ steps we obtain roughly $2^{\log n}=O(n)$ matrices. However, at this point, the matrices are all singletons, and no more matrix can be created. We will only decrease the number of matrices by each oracle call. Careful reader can trace the whole argument in Lemma 2.1 of [@FredericksonZ17].

For the more general case, one can find the proof in [@FredericksonJ84]. Note the proof is for selection, but one can easily modify it to work for search. 

Now, $n$ and $m$ is not known, but we can quickly using exponential search to find it. Indeed, we just have to apply exponential search in the first row and first column using the oracle. This gives us an extra $O(\log n + \log m)=O(\log nm)$ oracle calls. 

Let $k$ be the number of elements no larger than $\lambda^*$. We can get running time relative to $k$. Use exponential search until we find the first $i$ such that $M_{2^i,2^i}>\lambda^*$, and binary search to locate $t$. We have $t-1\le\sqrt{k}$. Using the qualifying lengths of the first row and first column obtained above (each at most $k$), one can solve the problem with $2$ matrices: one $(t-1)\times m$ matrix and one $n\times(t-1)$ matrix. The total running time is therefore $O(\log(2+k)+t\log(2+k/t))=O(t\log(2+k))$. In fact, we get $O(\log(2+k))$ oracle calls and $O(t\log(2+k))$ running time. Since $t-1\le\sqrt{k}$, this gives $O(\sqrt{k}\log(2+k))$ time.

Note if we relax on number of oracle calls. I know how to get a $O(\sqrt{k})$ running time.

::: Theorem
Given $\lambda^*$ and a $n\times m$ sorted matrix such that the $i$th row has $k_i$ elements no larger than $\lambda^*$, with $k_1\ge\cdots\ge k_n\ge k_{n+1}=0$. Let $k=\sum_{i=1}^n k_i$. We can find the largest entry at most $\lambda^*$, or report that none exists, in $O(\sum_{i=1}^n \log(2+k_i-k_{i+1})) = O(n\log(2+k/n^2))$ time.
:::

The idea is simple: scan rows from bottom to top, searching to the right from the next row's boundary with exponential search to find the largest element no larger than $\lambda^*$. This gives us the running time $O(\sum_{i=1}^n \log(2+k_i-k_{i+1}))$. The main difficulty is to show why it is $O(n\log(2+k/n^2))$. 

::: Lemma
  If $k_1\ge\cdots\ge k_n\ge k_{n+1}=0$ and $\sum_{i=1}^n k_i=k$, then $\sum_{i=1}^n \log(2+k_i-k_{i+1})=O(n\log(2+k/n^2))$.
:::

Once we show that, we can apply the theorem to the first $t-1$ rows and the first $t-1$ columns transposed (with $t-1\le\sqrt{k}$) to obtain $O(\sqrt{k})$ running time.

In fact, we can also get a very simple algorithm with running time $O(h \log(2+k/h))$, where $h$ is the number of stairs in the staircase shape. However, it also uses $O(h\log(2+k/h))$ oracle calls. The idea is to use exponential search to find the boundary of the staircase, but we switch between boundaries: horizontal then vertical. 

What about the best of both worlds? That is, $O(h\log(2+k/h))$ running time and $O(\log(2+k))$ oracle calls. 

There is an alternative algorithm which can be found in [@JacobR08]. The alternative algorithm is quite close to a post about [selection in a sorted matrix](https://chaoxu.prof/posts/2014-04-02-selection-in-a-sorted-matrix.html). The careful reader might observe the known search algorithms follow the exact same structure as algorithms for selection. Indeed, we *are* doing selection but we do not know the rank of the element. Intuitively, many selection algorithm, the rank is *only used* to remove the correct set of candidates. Hence this suggest one can modify the algorithm to use the oracle call in place of the rank. 

The paper [@JacobR08] actually also have an optimum algorithm. 

::: Theorem
Given a $n\times m$ sorted matrix where $n\leq m$ and there are $h\ge 1$ stairs (or $1$ for the trivial boundary), and an oracle that decides if a value is greater, less than or equal to $\lambda^*$. We can find the largest entry at most $\lambda^*$, or report that none exists, in $O(h\log(2+m/h))$ time and matrix access, and $O(\log(2+nm))$ oracle calls. 
:::
