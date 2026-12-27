---
title: Subset sum through balancing
tags: algorithms, subset sum
---

This is a note for Pisinger's balancing algorithm for subset sum [@Pisinger19991]. Let $\mathcal{S}$ be the set of all subset sums of $S$. The subset sum problem, the input is $S\subset \N$, and we are interested in checking if $t\in \mathcal{S}$. 

We define a variation of the subset sum problem. The _balanced subset sum problem_. In this problem, we are given a vector $v$ of integers(does not have to be positive). We let $M=\|v\|_\infty$. We are interested in find a subset that sums to $t\in [M]$. 

::: Theorem
  Each subset sum problem on $n$ elements can be reduced to a balanced subset sum problem in $n$ elements in $O(n)$ time. 
:::
::: Proof
  Consider the input to the subset sum problem $S$ and $t$. Return yes for $t=0$ and no for $t>\sum_{x\in S}x$. Greedily find a subset of elements $S'$, such that adding any other element will exceed $t$. Let $\|S'\|_1=t'$. If the greedy sum equals $t$, return yes. Now, we negate all the elements in $S'$, and ask for balanced subset sum with input set $-S' \cup (S\setminus S')$ and target number $t-t'$.
:::
Discard zeroes. Write the negative and positive entries as $A=(a_1,\ldots,a_{n_a})$ and $B=(b_1,\ldots,b_{n_b})$. Use prefixes $A_i,B_j$ and distinguish equal entries by index. Start with the empty sequence. If its current sum is at most $t$, append a positive entry. Otherwise append a negative entry. Within each list the indices used must increase. We may stop at any time.

For $0\le t\le M$, given a subset summing to $t$, take the first remaining selected entry of the required sign and stop on reaching $t$. Below $t$ some positive entry must remain and above $t$ some negative entry must remain. Every prefix sum lies in $[t-M,t+M]$.

Let $g(j,k)$ be the least $i$ such that a balanced sequence from $A_i,B_j$ sums to $k$, or $\infty$ if none exists. Then $g(j+1,k)\le g(j,k)$. For $0<i=g(j,k)<\infty$ a witness must use $a_i$.

One can get a recurrence relation for $g$ as below.

\[
g(j,k)= \min \begin{cases}
g(j-1,k)\\
g(j-1,k-b_j) & \text{if }k-b_j\leq t\\
i & \text{if }k-a_i > t \text{ and } i>g(j,k-a_i)
\end{cases}
\]

Set $g(0,0)=0$ and all other row-zero or out-of-range entries to $\infty$. For $j>0$, omit $b_j$, append it as the last entry, or end with a negative $a_i$. In the last case the preceding sequence uses negative indices strictly below $i$. Conversely each finite candidate in the recurrence gives such a sequence.
A direct dynamic programming implementation seems to imply a $O(n^2M)$ time algorithm, since there does not seem to be a quick way to obtain $i$. 

On the other hand, if we think bottom up instead of top down, we can obtain a better result. Below is the algorithm.

```text
BalancedSearch(v,t):
    if t == 0: return true
    a, b = negative and positive subsequences of v (1-based)
    n_a, n_b = len(a), len(b)
    if b is empty: return false
    M = max(abs(x) for x in v)           # assume 0 < t <= M
    inf = n_a + 1
    D[0..n_b, t-M..t+M] = inf
    D[0,0] = 0
    for j = 0..n_b:
        for k = t+M down to t-M:
            if D[j,k] == inf: continue
            if j < n_b:
                D[j+1,k] = min(D[j+1,k], D[j,k])
                if k <= t:
                    h = k + b[j+1]
                    D[j+1,h] = min(D[j+1,h], D[j,k])
            if j > 0 and k > t:
                for i = D[j,k]+1 .. min(n_a,D[j-1,k]):
                    D[j,k+a[i]] = min(D[j,k+a[i]], i)
    return D[n_b,t] < inf
```

The value $D[j,k]$ eventually equals $g(j,k)$. Note we can argue the running time is $O(nM)$, since for each fixed $k$, the final for loop can ran at most $n$ times. 
It is frustrating that the DP algorithm cannot be inferred directly from the recurrence relation. 
Indeed, we mainly obtained this through the fact that we can prune the search space if we start bottom up, which is unclear from the recurrence relation. 