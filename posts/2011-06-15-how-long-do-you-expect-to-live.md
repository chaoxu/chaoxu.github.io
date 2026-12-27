---
title: How long do you expect to live?
tags: probability
---

While discussing conditional probability, someone said the following: 

::: Problem
The expected life expectancy of some country is 70, and there exist people who die at every age before 70. What is the expected life expectancy for a 60 year old?
:::

Most people would answer 10. However, he continues:

> It could be 10, but for many distributions, it's likely more than that. You can convince yourself by thinking about the expected life expectancy for a 80 year old.

Let $X$ denote age at death, with $E[X]=70$ and $\Pr(X<60)>0$. Then $E[X-60\mid X\ge 60]>10$. The mean alone does not specify how much more. This follows directly from the proof of the following theorem:

::: Theorem
For any integrable real random variable $X$, if $\Pr(X\geq a)>0$, $E[X|X\geq a] \geq E[X]$.
:::
::: Proof
Put $c=\Pr(X<a)$. If $c=0$ the upper event is certain and equality holds. Otherwise $E[X\mid X<a]<a\le E[X\mid X\ge a]$, so $E[X]=cE[X\mid X<a]+(1-c)E[X\mid X\ge a]<E[X\mid X\ge a]$.
:::

In fact, one can easily modify the above proof and prove the next theorem:

::: Theorem
For any integrable real random variable $X$, if $x\geq y$ and $\Pr(X\geq x)>0$, then $E[X|X\geq x] \geq E[X|X\geq y]$. 
:::
Expected age at death is nondecreasing in the age already attained. Expected remaining lifetime need not be.