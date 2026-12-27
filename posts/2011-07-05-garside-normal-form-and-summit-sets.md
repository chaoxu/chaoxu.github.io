---
title: Garside Normal Form and Summit Sets
tags: braid group, BSU REU
---

Note: This is just some notes I organized after reading the survey on [computational problems in the braid group by Jonathan Boiser](https://web.archive.org/web/20111120012758/http://campillos.ucmerced.edu:80/~jboiser/boiserMSThesis.pdf). 
 
# The Garside Normal Form

::: {.Definition title="The Positive Braid Monoid"}
The positive braid monoid of $n$ strands is denoted as $B_n^+$. Such that $B_n^+\subseteq B_n$ and $B_n^+$ contain only word in the form $\sigma_{a_1}\ldots\sigma_{a_l}$.
:::

::: {.Definition title="The order relation"}
- $a\leq b$ if $ac = b$, where $a,b,c \in B_n^+$. $a$ is called the left divisor of $b$.
- $\gcd(a,b) = c$, if $cw = a$ and $cv = b$, such that $|c|$ is maximized, where $a,b,c,w,v\in B_n^+$. $c$ is called the greatest common divisor of $a$ and $b$.
:::

::: {.Definition title="The Fundamental Braid"}    
The fundamental braid, or half-twist, on $n$ strands 
\[
\Delta_n = (\sigma_1\ldots \sigma_{n-1})(\sigma_1\ldots\sigma_{n-2})\ldots(\sigma_1\sigma_2)\sigma_1.
\]

$\Delta$ is used for $\Delta_n$ if $n$ is obvious from the context.
:::

$\sigma_i\Delta = \Delta\sigma_{n-i}$ and $\sigma_i^{-1} = x_i\Delta^{-1}$ for some positive word $x_i$ are two important theorems the reader should check. Define a function $R$, such that $w\Delta = \Delta R(w)$ is true for all $w\in B_n$.

::: {.Definition title="The Garside Normal Form"}
The Garside normal form of a word $w\in B_n$ is $w = \Delta_n^m p$. $p\in B^+_n$, and $\Delta$ is not a factor of $p$. We define $\inf(w)=m$.
:::

If $w\in B^+_n$, find the largest $k$, such that $\Delta^k \leq w$, then $w = \Delta^k p'$, and it's a unique form.

If $w\in B_n$, first rewrite every $\sigma_i^{-k}$ in $w$ by $(x_i\Delta^{-1})^k$, where $r$ counts negative letters with multiplicity. Moving all the twists to the front (applying $R$ past generators) gives $w = \Delta^{-r} p$, where $p$ is a positive word. Then $p$ has a normal form $\Delta^{m}q$, so $w = \Delta^{m-r}q$, and it is uniquely determined.

Note the length of the positive word $p$ in the garside normal form is a constant, because all equivalent elements in $B^+_n$ have the same length.

::: {.Definition title="Simple elements"}
A positive braid $p$ is simple if $p\in\mathcal{D} = \{x | x \leq \Delta\}$.
:::

Note $\mathcal{D}$ generates the braid group.

::: Definition
$w$ has the Garside normal form $\Delta^m p$, then we define the following functions.
- The infimum, or the delta exponent, of $w$, $\inf(w) = m$
- The index of $w$, $\lambda(w) = |p| + m|\Delta|$.
:::

The index of $w$ is also $h-g$, where $h,g$ are the number of positive and negative generators respectively. No matter how $w$ is presented, the index is a constant. This is obvious because all braid relations doesn't change the index.

# The Summit Set
Let $[w]$ be the conjugacy class of $w$, in other words, $w'\in[w]$ if and only if $w = c^{-1}w'c$ for some $c\in B_n$. One write $w\sim w'$ if $w'\in[w]$

How can one check if $w\sim w'$? This is the conjugacy problem. A conjugacy class can be infinite; central elements, for example $\Delta^2$, have singleton classes. Search through the entire set is impossible. The solution is similar to the word problem, it's also about finding a "normal form" for $[w]$. There are special subsets of $[w]$, such that there exist an algorithm with input $w'$. The algorithm output the subset if and only if $w'\in [w]$.

One of the first set with this property is the summit set.

Define $\inf[w] = \sup \{\inf(x) | x \in [w]\}$.

::: {.Definition title="The Summit Set"}
The summit set of $w$ is written as $SS(w)$. 
\[
SS(w) = \{x | \inf(x) = \inf[w], x\in [w] \}
\]
:::

The summit set exists if there is an upper bound on $m$. Manipulate the index formula, we have $m = \frac{\lambda(w) - |p|}{|\Delta|}$. $m \leq \frac{\lambda(w)}{|\Delta|}$, therefore $m$ is bounded above. 

The summit set of $w$ is finite, and the size is bounded by $n^{\lambda(w) - |\Delta|\inf[w]}$. $\inf[w] = \frac{\lambda(w) - |p|}{|\Delta|}$, or $|p| = \lambda(w) - |\Delta|\inf[w]$. There are only finite many positive words with length $|p|$. 

::: Theorem
$w\sim w'$, $w,w'\in B_n$, then there exist a $c\in B_n^+$, such that $w=c^{-1}w'c$.
:::
Write $m=2j+\epsilon$ with $\epsilon\in\{0,1\}$. Since $\Delta^{2j}$ is central, $w=(\Delta^m p)^{-1} w' (\Delta^m p) = q^{-1} w' q$, where $q=\Delta^\epsilon p$ is positive.

::: Theorem
$w\in B_n$ and $x\in B_n^+$. For $a \in SS(w)$, if $x^{-1}ax\in SS(w)$, then $c^{-1}ac \in SS(w)$, where $c=\gcd(x,\Delta)$.
:::

The theorem implies that every word in the conjugacy class can be reached by repeat conjugation of simple elements.

::: Theorem
For $w,w'\in B_n$, $w\sim w'$ if and only if $SS(w) = SS(w')$
:::

# Complexity
## Complexity of the word problem
To solve the word problem with Garside normal form, one can always put it in the $\Delta^{-k}p$ form in linear time. Then factor out the $\Delta$ divisors in $p$, and test if the resulting word is 1. 

Factoring out the divisors can be done in quadratic time with respect to the word length by using a refined version of the Garside normal form, Thurston's left greedy normal form.

## Complexity of the conjugacy problem
Given the theorems, one can devise the following algorithm to solve the conjugacy problem:

1. Input $w$ and $w'$, present them in Garside normal form. 
2. Find $SS(w)$ and $SS(w')$. 
3. Test if $SS(w) = SS(w')$
 
The algorithm to find $SS(w)$:

Start a queue and a visited set with $w$. For each removed braid $a$, try all simples $s$. Insert $s^{-1}as$ if unseen and its infimum is at least $\inf(w)$. When the queue is empty return all visited elements of largest infimum. Use equality of braid elements when detecting repeats.

This search is finite by the index formula, which bounds both the exponent and the positive length at or above the starting level. Put $k=\inf(w)$. If $a=\Delta^k p$ and $x^{-1}ax=\Delta^k q$ with $p,q,x$ positive, then $px=R^k(x)q$. For $c=\gcd(x,\Delta)$, $R^k(c)$ left-divides both $px$ and $p\Delta=\Delta R(p)$. Hence it divides their left gcd $pc$, by cancellation in the positive braid lattice. Thus $c^{-1}ac=\Delta^k(R^k(c)^{-1}pc)$ stays at level at least $k$. Strip this simple prefix from $x$ and repeat. Every nonidentity positive $x$ has a nontrivial simple prefix. By the theorem above every summit element is reachable this way. Work depends on the visited set, potentially larger than $SS(w)$, which itself can be exponential in $l$ and $n$.
