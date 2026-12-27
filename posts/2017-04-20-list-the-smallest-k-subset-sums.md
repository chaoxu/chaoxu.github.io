---
title: List the smallest $k$ subset sums
tags: algorithm
---

::: Problem
Given a set of positive reals $\set{x_1,\ldots,x_n}$ where $x_1<x_2<\ldots<x_n$, 
find the smallest $k$ subset sums. 
:::

We can assume $n\leq k$, because we do not have to read $x_j$ if $j>k$. 

Torsten Gross and Nils Blüthgen posted [a $O(k^2)$ time solution on arXiv](https://arxiv.org/abs/1704.05795).

We show a $O(k\log k)$ time algorithm, which is optimal if we want to output the numbers in order.

We list the sums one by one by maintaining a priority queue of sums. Output the empty sum first and queue $\{1\}$ if it exists. For each nonempty $I$ popped, put $j=1+\max I$. If $j\le n$, queue $I\cup\{j\}$ and $(I\setminus\{\max I\})\cup\{j\}$. Store the sum and largest index.

Here is a python implementation. 

```python
import heapq

def first_k_subset_sums(x,k):
    n = len(x)
    if k <= 0:
        return []
    if n == 0:
        return [0]
    h = []
    output = [0] # need to account for the empty set
    heapq.heappush(h,(x[0],0))
    while h and len(output)<k:
        (u,b) = heapq.heappop(h)
        output.append(u)
        if b+1<n:
            heapq.heappush(h,(u+x[b+1],b+1))
            heapq.heappush(h,((u-x[b])+x[b+1],b+1))
    return output
```

If we want to output the sets themselves, not just the values, does the running time change? If a set $I$ is in the output, then all subsets of $I$ must also be in the output. Hence the largest set we can ever output has size $O(\log k)$. Therefore the total output length is at most $O(k\log k)$.

This is also a lower bound. For $x_i=2^i$ put $r=\lfloor\log_2 k\rfloor$ and assume $k\le 2^n$. The first $2^r$ sums use every subset of the first $r$ items. Their total size is $\sum_{i=1}^r i\binom{r}{i}=r2^{r-1}=\Omega(k\log k)$.

If we don't have to list the smallest $k$ subset sum values in order, then $O(k)$ is possible, see [this mathoverflow answer](https://mathoverflow.net/a/222341/6886) by [David Eppstein](https://www.ics.uci.edu/~eppstein/).

If we are interested in the smallest $k$ *distinct* subset sum. I don't know of any algorithm that performs better than $O(nk)$, even if we know that $n=\Omega(k)$.

# Acknowledgements {-}

I would like to thank Tana Wattanawaroon for helpful discussions and taking an interest in this problem.  