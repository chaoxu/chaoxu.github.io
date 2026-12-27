---
title: Filling up a bin using balls with divisible weights
tags: optimization, integer
---

This post shows how to solve the special case for [this problem](http://cs.stackexchange.com/questions/12441/is-it-np-hard-to-fill-up-bins-with-minimum-moves). The special case has exactly one bin, and each ball have weight a power of $2$. It is one of the [most popular unanswered problem on cs.stackexchange](http://cs.stackexchange.com/unanswered) as of writing.

::: {.Problem #prob:1}
  We are interested in solving the following integer program, 
  \[\begin{aligned}
  \text{Minimize:} & \sum_{i=1}^n |x_i-a_i| \\
  \text{subject to:} & \sum_{i=1}^n w_i x_i = c\\
  & 0\leq x_i \leq b_i \text{ for all } 1\leq i \leq n.
  \end{aligned}\]
  where each $w_i$ is a power of $2$ for all $1\leq i\leq n$. Assume $w_i\leq w_{i+1}$. Assume $a_i,b_i$ are integers with $0\le a_i\le b_i$.
:::
In fact, we do not require the $w_i$s are powers of $2$. We can establish polynomial time as long as each ratio $w_{i+1}/w_i$ is an integer bounded by a polynomial in terms of the input size for all $i$. For successive distinct weight magnitudes of ratio $r$, keep $b$ unit groups if $b<r$; otherwise keep $r-1+((b-r+1)\bmod r)$ unit groups and carry the remaining copies in groups of $r$ to the next magnitude (continuing separately for each type, using radix $2$ beyond the last magnitude). However, for simplicity of exposition, assume $w_i$s are powers of $2$. We do not know the case when $w_{i+1}/w_i$ is unbounded.

Consider a more natural problem without the absolute values.

::: {.Problem title="$0$-$1$ exact knapsack problem with divisible weights" #prob:2}
  We are interested in solving the following integer program, 
  \[\begin{aligned}
  \text{Minimize:} & \sum_{i=1}^n c_i x_i \\
  \text{subject to:} & \sum_{i=1}^n w_i x_i = t\\
  & x_i \in \{0,1\} \text{ for all } 1\leq i \leq n\\
  \end{aligned}\]

  where $w_1,\ldots,w_n$ are nonzero integral weights with $w_i\mid w_{i+1}$ for $1\le i<n$. $w_i$ can be negative.
:::

We show [@prob:1] reduces to [@prob:2] with polynomial blow up, and [@prob:2] can be solved in polynomial time.

# Reduction

The reduction goes through a few steps. We start with the integer program in [@prob:1], and let $y_i = a_i-x_i$, and we get

\[\begin{aligned}
\text{Minimize:} & \sum_{i=1}^n |y_i| \\
\text{subject to:} & \sum_{i=1}^n w_i y_i = \sum_{i=1}^n w_i a_i - c\\
& a_i-b_i\leq y_i \leq a_i \text{ for all } 1\leq i \leq n\\
\end{aligned}\]

Let $c' = \sum_{i=1}^n w_ia_i -c$, and $l_i = a_i-b_i$ and $u_i = a_i$.

\[\begin{aligned}
\text{Minimize:} & \sum_{i=1}^n |y_i| \\
\text{subject to:} & \sum_{i=1}^n w_i y_i = c'\\
& l_i \leq y_i \leq u_i \text{ for all } 1\leq i \leq n\\
\end{aligned}\]

Let $y_i=y_i^+ - y_i^-$, where $y_i^-,y_i^+\geq 0$, we can remove the absolute value.

\[\begin{aligned}
\text{Minimize:} & \sum_{i=1}^n y_i^+ + y_i^- \\
\text{subject to:} & \sum_{i=1}^n w_i y_i^+ + \sum_{i=1}^n -w_i y_i^- = c'\\
& l_i \leq y_i^+- y_i^- \leq u_i \text{ for all } 1\leq i \leq n\\
& y_i^-, y_i^+\geq 0 \text{ for all } 1\leq i \leq n\\
\end{aligned}\]

Observe that we can separate the inequalities involving $y_i^+ - y_i^-$, because there is always an optimal where $y_i^-$ or $y_i^+$ is $0$.

::: Remark
  This observation fails when the number of bins is more than $1$.
:::

\[\begin{aligned}
\text{Minimize:} & \sum_{i=1}^n y_i^+ + y_i^- \\
\text{subject to:} & \sum_{i=1}^n w_i y_i^+ + \sum_{i=1}^n -w_i y_i^- = c'\\
& 0 \leq y_i^+ \leq u_i \text{ for all } 1\leq i \leq n\\
& 0 \leq y_i^- \leq -l_i \text{ for all } 1\leq i \leq n\\
\end{aligned}\]

This is an integer program as a bounded exact knapsack problem.

\[\begin{aligned}
\text{Minimize:} & \sum_{i=1}^n x_i \\
\text{subject to:} & \sum_{i=1}^n w_i x_i = c\\
& 0 \leq x_i \leq b_i \text{ for all } 1\leq i \leq n\\
\end{aligned}\]

Finally, for a bound $b$ put $q=\lfloor\log_2(b+1)\rfloor$. Take groups $1,2,\ldots,2^{q-1}$ in powers of two and add one group for each set bit of $b-(2^q-1)$. Each group of size $d$ gives one binary item of weight $dw_i$ and cost $d$. Sort by absolute weight. The blow up in problem size is at most a factor of $O(\log \max_i b_i)$. We can get the integer program in [@prob:2], and also the weights are all powers of $2$. The reduction runs in polynomial time with respect to input size.

# Solving [@prob:2]

[Yuzhou Gu](http://sevenkplus.com/) noted that the integer program in [@prob:2] has a dynamic programming solution.

Let $D[m,k]$ to be the optimal value to the following problem

\[\begin{aligned}
\text{Minimize:} & \sum_{j=1}^m c_j x_j \\
\text{subject to:} & \sum_{j=1}^m w_j x_j = k |w_m| + t \bmod |w_m|\\
& x_j \in \{0,1\} \text{ for all } 1\leq j \leq m\\
\end{aligned}\]

Use nonnegative remainders. Take $|w_0|=1$, $D[0,0]=0$ and all other row-zero entries infinite. The claim is that $D[m,k]$ can be expressed by the following recurrence relation.

\[
D[m,k] = \min_{x_m\in \{0,1\}}\left(c_m x_m+D\left[m-1,\frac{|w_m|k- w_m x_m+(t\bmod |w_m| - t\bmod |w_{m-1}|)}{|w_{m-1}|}\right]\right)
\]

Note that $|k|$ is at most $m$. Therefore the table has at most $O(n^2)$ entries. To obtain the solution to the original equation, read $D[n,\lfloor t/|w_n|\rfloor]$, with out-of-range or impossible entries equal to $+\infty$. Clearly, this runs in polynomial time.