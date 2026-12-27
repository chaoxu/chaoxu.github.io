---
title: The related employer controlled group
tags: tax, 401(k)
---

Disclaimer: Not an accountant nor a lawyer.

For employees in the US, employers (not just the employee) can contribute to the employee's retirement fund 401(k). For 2022 the annual additions limit for a participant is generally the lesser of $M=\$61,000$ and 100% of compensation. Annual additions generally include both employee and employer contributions, apart from eligible catch-up contributions, and allocated forfeitures. The employer's defined contribution plans are aggregated for that participant. Unrelated employers can have separate limits. 

See [Michael Kitces's excellent article about the problem](https://www.kitces.com/blog/coordinating-contributions-multiple-employer-sponsored-defined-contribution-plans-401k-defined-benefit/).

Kitces's article outlined there are two ways to determine if some entities are related. Here we focus on the easier one, the controlled group. Another good source for controlled groups is [betterment's article](https://www.betterment.com/401k/resources/controlled-groups). 

We will be very specific about the statement, what is *unrelated*? Unfortunately. What IRS defined as controlled group does not give us a equivalence relation. So here is an overview of what is actually happening.

The IRS produce rules that group companies into sets of what is called controlled groups. The idea is these companies are controlled by the same entity. So they could as well be made into a single company. For this limit the controlled group is treated as one employer for an employee's 401(k). A corporation belonging to more than one group counts in each group. The groups may overlap.

Now, we want to distill the information to a mathematically formal one.

Consider we have a directed graph. The edges has a weight function $w:V\times V \to [0,1]$. Note for simplicity of exposition, $w(a,b)$ for an edge that doesn't exists is defined as $0$. For each vertex, it satisfies sum of the weight of in edges is at most $1$.

The intuition is $w(a,b)$ means the proportion of $b$ that is owned by $a$. I model corporations with one class of stock and direct holdings only. The sets $S$ consist of corporations outside $U$. Take $w(v,v)=0$ and draw only edges of positive weight. In this simplified graph model, for the general parent test let $Q(r)$ mean $r\geq 0.8$. For the annual additions limit in §415, use $Q(r)$ meaning $r>0.5$ instead, in both parent tests.

There is a special subset of vertices $U$. It correspond to individual, trusts and/or estates.

We define a few terms.

1. A set $S$ of entities is a P-set, if $S$ have the following property.
    - there exists a special vertex $p\in S$, called the parent.
    - Every vertex of $S$ is reachable from $p$ in $G[S]$. For each $v\in S\setminus\{p\}$ we have $Q(\sum_{u\in S\setminus\{v\}}w(u,v))$.
    - For at least one $v\in S\setminus\{p\}$, let $d_v=1-\sum_{u\in S\setminus\{p,v\}}w(u,v)$. We require $d_v>0$ and $Q(w(p,v)/d_v)$.
2. A set $S$ is a B-set, if $|S|\geq 2$, and there exists a set $T\subseteq U$ such that $|T|\leq 5$, $w(t,v)>0$ for every $t\in T$ and $v\in S$, and
    - $\sum_{t\in T} w(t,v)\geq 0.8$ for each $v\in S$,
    - $\sum_{t\in T}\min_{v\in S}w(t,v)>0.5$.
3. A set $S$ is a C-set, if $|S|\geq 3$ and
    - for each $v\in S$, $v$ is in a P-set contained in $S$, or a B-set contained in $S$.
    - at least one vertex $v\in S$ is a parent vertex of some P-set contained in $S$, and is also a vertex of a B-set contained in $S$.


The P-set, B-set and C-set reflects Parent-Subsidiary Controlled Group, Brother-Sister Controlled Group and Combined Controlled Group, respectively. Note I'm still simplifying here. There are some attribution problems. For example, someone could own a trust which owns a company, and this has to be taken into consideration for the controlled groups.

Here I found a few useful facts.

1. It's possible that two B-set $A$ and $B$ intersects, but $A\cup B$ is not a B-set:

    Consider there are two sets of size $5$ in $U$, $T_1$ and $T_2$. $|T_1\cap T_2| = 1$.

    Consider two sets $A = \set{a,c}$ and $B=\set{b,c}$.
    For each vertex $v\in T_1\setminus T_2$, there is an edge $va$ with weight $1/8$, and edge $vc$ with weight $1/20$. 
    For each vertex $v\in T_2\setminus T_1$, there is an edge $vb$ with weight $1/8$, and edge $vc$ with weight $1/20$. 
    For $v\in T_1\cap T_2$, there is an edge $vc$ with weight $3/5$, $va$, $vb$ with weight $1/2$.
    All other weights are zero. For each pair the five owners hold $1$ of the private company and $4/5$ of $c$, with identical ownership $1/2+4/20=7/10$. Only the common owner holds all three, and that owner alone fails the 80% test.

    The claim is that $A$ and $B$ are both B-set, but $A\cup B$ is not. This is because no subset of $T_1\cup T_2$ with size no larger than $5$ can make sure incoming weights for each vertex in $A\cup B$ is at least $0.8$.

2. $A\subseteq B$ and $B$ is a B-set, then $A$ is a B-set if $|A|\geq 2$.

3. If the ownership graph is acyclic, the union of two intersecting P-sets is a P-set.

    Let $v$ be the first common vertex in a topological ordering. Unless $v$ is a parent of one of the sets, it receives more than half its weight from each of two disjoint sets of predecessors, impossible. If $v$ is the parent of $A$, take the parent of $B$ as parent of the union. It reaches $v$ and hence all of $A$. Every required incoming sum still meets its bound, and the first nonparent in the union witnesses the parent test. The other case is symmetric.

    In a finite DAG, each vertex belonging to a P-set belongs to a unique maximal P-set.

4. If any set is a C-set, then the union of all P-sets and B-sets is a C-set.

    Looking at the letter of the law, any C-set together with some other P-set and B-set is still a C-set. This means two companies that is not related in any way can be classified to be related.