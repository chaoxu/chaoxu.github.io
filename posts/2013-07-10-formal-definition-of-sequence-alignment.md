---
title: Formal Definition of Sequence Alignment
tags: alignment
---

Consider an alphabet $\Sigma$ and two sequences $s$ and $t$ on $\Sigma$. Let $\bar{\Sigma} = \Sigma\cup \{\diamond\}$ where $\diamond$ is some symbol not in $\Sigma$, it's called the gap symbol. $M:\bar{\Sigma}\times \bar{\Sigma}\to \Z$. We have a gap penalties functions $g_s,g_t:\N\to \Z$. The functions are monotonic and are $0$ at $0$. The four boundary gap penalty coefficient $b_s,b_t,e_s,e_t\in \{0,1\}$. We want to find the alignment score between the two sequences.

A gap is a maximal substring consisting of only $\diamond$'s. Let $\mathcal{R}(u)$ consist of the maximal gap intervals $[i,j]$ of $u$. Set $G(b,g,e,u)=\sum_{[i,j]\in\mathcal{R}(u)} b^{[i=1]}e^{[j=|u|]}g(j-i+1)$, where a factor with exponent zero is $1$.

\[
A(u,v) = \sum_{i=1}^{|u|} M(u_i,v_i) + G(b_s,g_s,e_s,u) + G(b_t,g_t,e_t,v)
\]

Define $S$ and $T$ to be the set of all strings that can be formed by inserting $\diamond$ into $s$ and $t$ respectively. For each column $i$, require $(u_i,v_i)\ne(\diamond,\diamond)$.

The alignment score is defined as 
\[
\max \{A(u,v) : |u|=|v|, u\in S, v\in T, (u_i,v_i)\ne(\diamond,\diamond)\ \forall i\}
\]

Now, once one write an algorithm for this problem, it can be used for many sequence alignment problems on [Rosalind](http://rosalind.info/).

- [Hamming Distance](http://rosalind.info/problems/hamm/): for equal lengths forbid gaps, set $M(a,b)=-[a\ne b]$ and negate the optimum.
- [Finding a Shared Spliced Motif](http://rosalind.info/problems/lcsq/), longest common subsequence. $M(a,a)=1$ for $a\in \Sigma$, $0$ otherwise. Everything else is $0$.
- [Edit distance](http://rosalind.info/problems/edit/): Levenshtein distance; set $M(a,b)=-[a\ne b]$ on letters, zero on gap columns, $g_s(r)=g_t(r)=-r$, and all four coefficients to $1$. Negate the optimum.
- [Global alignment](http://rosalind.info/problems/glob/): $(b_s,e_s,b_t,e_t)=(1,1,1,1)$ (with zero column score for a gap, charging gaps through $g_s,g_t$ alone).
- [Overlap alignment](http://rosalind.info/problems/oap/): $(b_s,e_s,b_t,e_t)=(1,0,0,1)$ (aligning a suffix of $s$ against a prefix of $t$).
- [Fitting alignment](http://rosalind.info/problems/sims/): $(b_s,e_s,b_t,e_t)=(1,1,0,0)$ (free leading and trailing gaps on $t$).
- [Semiglobal alignment](http://rosalind.info/problems/smgb/): $(b_s,e_s,b_t,e_t)=(0,0,0,0)$.
- Substring Matching (exact match of $t$ in $s$): use fitting boundaries $(b_s,e_s,b_t,e_t)=(1,1,0,0)$, allow only equal letter pairs and leading or trailing gaps in $t$, and test feasibility.
