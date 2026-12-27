---
title: Applications of finger trees
tags: Data Structure, Algorithm
---

# Finger trees

Consider a data structure $S$ that maintains a sequence of monoid elements from $(M,\cdot)$. Say, the sequence is $a_1,\ldots,a_n$. It has four operations. All time are amortized and not worst case.

1. $split(S,p)$, $p:M\to \{0,1\}$ is a monotonic predicate on $M$, i.e. $p(ab)\geq p(a)$. It split the sequence at position $t$, such that $p(\prod_{i=1}^j a_i) = 0$ for all $j < t$, and $p(\prod_{i=1}^j a_i) = 1$ for all $j\geq t$. This takes $O(\log(2+\min(t,n-t)))$ time.

2. $concat(S,T)$, concatenate sequence represented by $S$ and the sequence represented by $T$. If the length of the sequences are $n$ and $m$, respectively, then this operation takes $O(\log(2+\min(n,m)))$ time.

3. $product(S)$, returns $\prod_{i=1}^n a_i$ in $O(1)$ time.

4. $map(S,f)$, apply $f$ to every entry in the sequence. So $S$ would represent $f(a_1),\ldots,f(a_n)$. This operation takes $O(1)$ time.

There is one operation $Empty()$ that produce an empty sequence.

We have to first make a few assumptions: All monoid operations take $O(1)$ time. All map we consider can be evaluated in $O(1)$ time AND we can compute $h = f\circ g$ in $O(1)$ time. Each allowed map induces a constant-time action $F_f$ on stored summaries, preserving concatenation and the empty summary, with $F_{f\circ g}=F_f\circ F_g$. On a singleton this must give the summary of its mapped entry. Update the summary immediately and compose the new tag after the old one. Note this means we compute (a representation) of the function $h$ itself, and we can use this representation to compute $h(x)$ in $O(1)$ time.

Otherwise, all "$O(T)$ time" should be replaced with "$O(T)$ monoid operation, function evaluation, function composition and constant time operations.". 

Such data structure exists. The first $3$ operation are supported by finger tree [@Hinze2006]. It is not hard to add the last operation, the idea is to tag nodes with an function $f$(in the beginning $f$ is just the identity), and it means "apply $f$ to everything below!". It propagate only when the lower level nodes need to be accessed, therefore the cost would be charged into the other operations. Many other binary search trees probably can implement these operations too. For example, if the dynamic optimality conjecture for splay tree is true, it be best to use splay tree for implementation. However, that's beside the point. The point is to have an abstract data structure over a monoid sequence. The abstraction deals away with all the mess hidden by the data structure. 

# Extend its power

Finger tree can be extended to query elements by giving indices of the element: take the Cartesian product of the monoid and $(\N,+)$, and we get a new monoid. So we can just assume our data structure has the following extensions:

1. $splitAt(S,i)$, split the sequence to two sequence $A$ and $B$ at the $i$th index in $O(\log(2+\min(i,n-i)))$ time.

2. $insertAt(S,i, x)$, insert element to the $i$th position.

3. $delete(S,i)$, delete the element at $i$th position.

Another interesting extension is allowing one to $reverse(S)$ the sequence in $O(\log n)$ time. This become much more complicated. 

# Application

There are some common application of finger trees.

1. Stack, queue, dequeue with product operation, all amortized constant time. As a special case, it would solve the [min stack problem](http://www.geeksforgeeks.org/design-and-implement-special-stack-data-structure/). 

2. Random access sequence, which is related to the [rope](http://en.wikipedia.org/wiki/Rope_%28data_structure%29) data structure.

3. Ordered sequence(sorted list).

4. Priority queues.

5. Interval trees, segment trees.

Most of the above has been described in [@Hinze2006], but we will talk about three applications that usually not mentioned by others. 

## Merge sorted lists in optimal time bound

::: Theorem
  If $S$ and $T$ are two ordered sequences of length $n$ and $m$, respectively, with $1\le n\leq m$. Both ordered sequences are represented by finger trees. Compute the finger tree representation of $S\cup T$ takes $O(n\log(1+m/n))$ time.
:::
Split $T$ into $n$ pieces one by one by split along the $i$th element of $S$ to the second part of the $i$th produced piece for all $i$, then concatenate all of them. The splitting takes $O(\sum_{i=1}^n \log(2+t_i))$ time, where $t_i$ is the size of the $i$th piece. By concavity, we have the time for split is $O(\sum_{i=1}^n \log(2+t_i)) = O(n \log(1+m/n))$, and concatenation time is similar.

## Solve the Klee's measure problem

This section shows how the map operation is quite crucial because we can make *range updates*.

The motivation came from the following question. Can finger tree substitute for the [popular competitive programming data structure segment tree](http://letuskode.blogspot.com/2013/01/segtrees.html), a special case of the real [segment tree](http://en.wikipedia.org/wiki/Segment_tree)? This is not possible, and it's not because the large hidden constants. A single update at index $i$ takes two splits and a rejoin. A uniform lazy tag on bare entries cannot add each entry's current index to it simultaneously. This operation make little sense if we allow insert and deletions, but many use of segment tree do not consider insert and deletes.

Fortunately, [Klee's measure problem](
http://en.wikipedia.org/wiki/Klee%27s_measure_problem), the problem that caused the invention of segment tree can be solved with a finger tree. We show how to solve it in 1D. It's well known how to [use it for solving the $n$D version](http://cstheory.stackexchange.com/questions/17252/number-of-maximum-overlap-in-n-dimensions/17374).

We produce another data structure, such that each operation takes $O(\log n)$ amortized time. Where $n$ is the number of times we called insert.

We maintain a collection of intervals with data structure $D$, there are 3 operations.

1. $insert(D,a,b)$, insert interval $(a,b)$ into the collection.
2. $delete(D,a,b)$. Delete a interval $(a,b)$ from the collection, we assume it's always a interval inserted before.
3. $measure(D)$. Find the measure of the union of all intervals in the collection. 

::: Remark
  It can be sharpened such that $n$ is the number of intervals inside the data structure. We just do a global rebuild if the number of interval doubled or reduced to half since the last global update. Also, $measure()$ actually only take constant time.
:::
Partition the finite span of the endpoints seen so far into half-open elementary intervals, extending it with zero-count cells as needed. Split cells at new endpoints, preserving counts. Store $(m,L_{\min},L_{\rm tot},r_{\max})$ for minimum count, length attaining it, total length and largest right endpoint. A cell $[l,r)$ of count $c$ stores $(c,r-l,r-l,r)$. The empty summary is $(+\infty,0,0,-\infty)$. Combine by taking the smaller minimum, summing the minimizing lengths of children attaining it, adding total lengths and taking the larger right endpoint. Split by right endpoint to isolate $[a,b)$. Add $+1$ or $-1$ to the minimum on that part, compose tags by addition and rejoin. Delete only a currently present copy. The measure is $L_{\rm tot}-[m=0]L_{\min}$.

## The local ranking sequence
The ranking sequence of a sequence of distinct numbers $a_1,\ldots,a_n$ is defined as $b_1,\ldots,b_n$, where $a_i$ is the $b_i$th smallest element.
Given a sequence of unique integers $a_1,\ldots,a_n$, we want to design a data structure to query $Q(i,j)$, which returns the ranking sequence of $a_i,\ldots,a_j$. 

Store pairs of values and references to their occurrences in a static balanced binary tree with $O(n\log n)$ preprocessing space. Decompose the query range into $O(\log n)$ canonical subtrees. Merge their sorted lists from the two fringes in increasing block size, then write each rank to its occurrence and read the occurrences in sequence order. This answers $Q(i,j)$ in $O(\log n+j-i+1)$ time. There are a few other variants, but seems quite hard to adapt a finger tree for [@Chang2012517]. 
