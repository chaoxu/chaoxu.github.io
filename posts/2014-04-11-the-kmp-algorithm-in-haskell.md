---
title: The KMP algorithm in Haskell
tags: Algorithm
---

Almost all the string algorithms I read are doing index manipulations somewhere. 
However meddling with indices are never a smart move in pedagogical settings. 
For example, see the code for the [KMP algorithm in C](http://www-igm.univ-mlv.fr/~lecroq/string/node8.html). 
It's short, to the point, and elegant in it's own way. 
Except it's hard to see the meaning behind all the operations.

As an example, this article demonstrates how to write the KMP string matching algorithm without all those indices. 

The KMP string matching algorithm solves the following problem.

::: Problem
  Given a string $pat$ of length $m$, return if it exist in $text$ of length $n$ in $O(n)$ time.
:::

Half of the KMP algorithm implementations are actually [the MP algorithm](http://www-igm.univ-mlv.fr/~lecroq/string/node7.html).
[Twan van Laarhoven's implementation](http://twanvl.nl/blog/haskell/Knuth-Morris-Pratt-in-Haskell), the earlier version of the [KMP](http://hackage.haskell.org/package/KMP-0.1.0.2) package and even [Wikipedia's page](http://en.wikipedia.org/wiki/Knuth%E2%80%93Morris%E2%80%93Pratt_algorithm). 
Although both KMP and MP runs in $O(n)$ time, KMP uses at most $O(\log m)$ time to advance to match the next element in the list when MP could take $O(m)$ comparisons. More concretely, KMP could output the sequence $m_0,\ldots,m_{n-1}$ in $O(n)$ time, where $m_i=1$ iff $pat$ is a suffix of $text[0..i]$, and the time between output is $O(\log m)$.  
This added benefit comes at a cost.
In the MP algorithm, the failure table has only one $-1$. KMP can have several $-1$ entries. If the next test at a fallback state repeats the failed test, we skip that state. We use `Null` for $-1$.

Comparing to the [KMP package](http://hackage.haskell.org/package/KMP-0.1.0.2), the implementation here doesn't use any array.

# The algorithm

We build an automaton $A$ using a input string $S = a_0,\ldots,a_{m-1}$. 
The automaton consist of states $nil,s_0,\ldots,s_{m-1}$.

Because of laziness, it is built incrementally.
The total running time is $O(n)$, even if $m$ is much larger than $n$.

At $s_i$ a mismatch follows $f_i$ without consuming the character. At $nil$ consume it and return to $s_0$. A match consumes it and advances to $s_{i+1}$ for $i<m-1$. At $s_{m-1}$ a match reports success and continues at the state for $b(S)$. 
We call $a_i$ the value of $s_i$.

One would also want to know if an state is accepting state or not. This prompt us to use the following declaration for the automaton.  

```haskell
data Automaton a = Node {value   :: a,
                         success :: Automaton a,
                         failure :: Automaton a,
                         accept  :: Bool
                         } | 
                   Null {success :: Automaton a,
                         accept :: Bool}

isNull (Null _ _) = True
isNull _ = False
```

Assume we have built a automaton, then doing a matching is quite easy. Just simulate the automaton.
It's important to notice the `next` and `stay` are saying if we want to read the next character or stay at the same character.
The code below is a generalized version of matching. It basically does a fold while we match.
`isInfixOf'` is an example of how to use `matchFold` to test if a list is a infix in another list.

```haskell
matchFold :: Eq a => Automaton a -> [a] -> ([a]->b->b) -> ([a]->b->b) -> b -> b
matchFold _ [] _ _ identity = identity
matchFold state text nomat mat identity = match' state text
  where match' _ [] = identity
        match' a (x:xs)
          | not (isNull a) && value a /= x = stay
          | not (accept a)                 = nomat (x:xs) next
          | otherwise                      = mat   (x:xs) next
          where next = match' (success a) xs
                stay = match' (failure a) (x:xs)

isInfixOf' :: Eq a => [a] -> [a] -> Bool
isInfixOf' pattern text
 | null pattern = True
 | otherwise    = or $ matchFold (buildAutomaton pattern) text (const (False:)) (const (True:)) []
```

It is obvious how we can build the entire automaton except for the failure transition. 

Another way to reason about it. 
We impose an order on a set of strings $S$ by measuring the length of the string, so this order is a linear order when the set of strings have different length. Let $Prefixes(s)$ to be the set of all prefixes of $s$, $Suffixes(s)$ to be the set of all suffixes of $s$.
\[\begin{aligned}
Border(s) &= Prefixes(s)\cap Suffixes(s)\\
Border'(sa) &= \{x|x\in Border(s),xa\not\in Border(sa)\}\\
b(s) &= \max(Border(s)\backslash \{s\})\\
b'(sa) &= \max(Border'(sa))
\end{aligned}\]

Assume we try to compute $b(x)$ for a string $x$, we first build the function $next$, such that $next$ iterates through $Prefix(x)$ by length, and $last$ is a function that returns the last element in the string. Use $\max\emptyset=\bot$ for $Border'$, and set $b(a)=\epsilon$ and $b'(a)=\bot$.
We have the following relation for a nonempty prefix $s$ of $x$ and a character $a$ in the alphabet (with $u=next(b(s))$):

\[
b(sa) = \begin{cases} next(b(s)) & last(next(b(s))) = a\\
        b(b(s)a) & otherwise \end{cases}
\]

\[
b'(sa) = \begin{cases} b'(u) & last(u) = a\\
        b(s) & otherwise \end{cases}
\]
In fact, one can see the failure function is precisely $b'$. What's not clear is how can one compute this function without keep track of the entire history of $b$.

The essential function is `build ys s`. It builds the automaton by consume the remaining string, and `s` records essential information to compute the transition of the failure function.

Let $t$ be the nonempty prefix already read, $x$ the next pattern character and $s$ the state for $b(t)$. The new node tests $x$. Its failure is $b'(tx)$, namely `failure s` if `x == value s` and `s` otherwise. The state passed to the next build represents $b(tx)$. It is `success s` on equality. Otherwise follow failure links until a match or `Null`, then take `success`.

```haskell
buildAutomaton :: Eq a => [a] -> Automaton a
buildAutomaton (x:xs) = automaton
  where automaton = Node x (build xs automaton) (Null automaton False) (null xs)
        build [] s = s
        build (x:xs) s
         | x == value s = success s `nextNode` failure s
         | otherwise    = newS      `nextNode` s
         where nextNode a b = Node x (build xs a) b (null xs)
               newS         = success $ until (\s->isNull s || x == value s) failure s
```