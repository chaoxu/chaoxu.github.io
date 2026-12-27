---
title: Find the period of a nice eventually periodic sequence
tags: algorithms, infinite sequence
---

A sequence is periodic if $s_i = s_{i+p}$ for all $i$, where $p>0$ is called a period.
A sequence is eventually periodic if there exists a $n$ and $p$, such that $s_i = s_{i+p}$ for all $i>n$. The sequence with index above $n$ is the *periodic part*.

A sequence is called *$u$-normal*, if there exists $s_i=s_{i+p}$ for some $p>0$ for all $i$ in a interval of length $u$, then the sequence starting at $s_i$ is part of the periodic part. 

When does $u$-normal sequence comes up? Consider we have a recurrence relation that produces a sequence. Say it is of the form $a_n = f(a_{n-1},a_{n-2},\ldots,a_{n-u})$. The sequence $a_1,\ldots$ is $u$-normal.

::: Problem
Given a oracle that can take input $i$ and return the $i$th element in a $u$-normal eventually periodic sequence $a$ with least eventual period $p\le u$ and preperiod $n\ge 0$. Find the smallest lexicographic pair $(n,p)$ where $p>0$, such that $a_i=a_{i+p}$ for all $i>n$.
:::

One can solve this problem in $O(u\log(2+n/u))$ time.
To test $q\ge n$, compute the prefix function of $a_{q+1},\ldots,a_{q+2u}$. Put $r=2u-\pi[2u]$, the least period of this window. Accept if $r\le u$. If $q\ge n$, the window has period $p$, hence $r\le p$. Conversely, if $r\le u$, its first $u$ symbols match those shifted by $r$, so $u$-normality gives $q\ge n$. On acceptance the equalities cover all $p$ phases of the tail, hence $r$ is an eventual period and $r=p$.

Test $0$ first. By doubling and binary searching multiples of $u$, find the first accepted multiple $n'$. Starting at $i=n'$, decrease $i$ while $i>0$ and $a_i=a_{i+p}$. Return $(i,p)$. At most $u$ backward comparisons are needed, since the previous multiple failed or $n'=0$.

The total running time is $O(\log(2+n/u))$ calls to $O(u)$ time string matching. The total running time is therefore $O(u\log(2+n/u))$.

In many applications, we do not get oracle access to $i$th index of the sequence. But we can read the sequence from the beginning as a list. In that case, we don't do binary search, but linear search. Advance the index by $u$ and obtain $n'$, and test if $n$ is no larger than the current point. If so, again we have $n\in [n'-u,n']$ and reduce to the previous problem. If not, advance the index by $u$ again and repeat. This gives us a $O(n+u)$ time algorithm.
