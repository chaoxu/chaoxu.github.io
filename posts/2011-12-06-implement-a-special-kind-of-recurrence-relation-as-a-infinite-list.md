---
title: Implement a special kind of recurrence relation as a infinite list
tags: Haskell
---
A common recurrence has the form
\[
a_n = \begin{cases}
   \sum_{i=0}^\infty b_ia_{n-m_i} &\text{if }n>k\\
   c_n & \text{if }n\leq k
       \end{cases},
\]
where $m_i$ and $b_i$ are both *infinite* sequences, and $c_i$ is a finite sequence. Take a nondecreasing sequence of positive integer delays $m_i$ tending to infinity, and $a_j=0$ for $j<0$, with $b_i, a_i, c_i$ in the same ring. Each sum then has finitely many potentially nonzero terms, all using earlier values.

One can use a balanced binary tree to store the entire infinite list, and the time to generate the $n$th element is $O(d(n)\log n)$, where $d(n)=|\{i:m_i\le n\}|$ counts multiplicity.

Using an array would make it $O(d(n))$, but it is too imperative for our taste, how about we only use list and achieve $O(d(n))$ time, elegantly?

The idea is that we are summing the first item of infinite many stacks. However we don't have to really sum the infinite stacks, we only sum the stack we require. [The code](https://gist.github.com/1438136): 

<script src="https://gist.github.com/1438136.js?file=rec.hs"></script>

What's a practical usage of this? Produce an infinite list of partition numbers in 3 lines of code: the pentagonal-number recurrence takes $O(n^{3/2})$ arithmetic operations for the first $n$ terms, or $O(n^2)$ bit operations with ordinary integer addition. [The code](https://gist.github.com/1438142)

<script src="https://gist.github.com/1438142.js?file=PartitionNumbers.hs"></script>