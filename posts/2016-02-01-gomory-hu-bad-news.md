---
title: No nice generalization of Gomory-Hu tree
tags: Algorithm
---

[Gomory-Hu tree](https://en.wikipedia.org/wiki/Gomory%E2%80%93Hu_tree) of a graph $G$ is a weighted graph $H$ on the same set of vertices. It has the two nice properties.

1. It is a tree. 
2. For every $s,t$, there exist a min-$st$-cut in $H$ that is also a min-$st$-cut in $G$ and has the same value in both graphs.

We could ask for a generalization. Given a graph $G$, can we find some _nice_ graph $H$ such that

For every $S,T$ such that $1\leq |S|,|T|\leq k$ and $S\cap T=\emptyset$, there is a min-$ST$-cut in $H$ that is a min-$ST$-cut in $G$ and has the same value in both graphs.

We recover Gomory-Hu tree when $k=1$. There were some consideration of a problem similar to this [@2015arXiv151108647C]. 

There are various useful definition of _nice_ , for example sparse or bounded treewidth. 
Likely none of them would apply, because we can show that for $k=2$, there are graphs where $H$ is almost the complete graph. 

Let $G$ be the complete graph on $n$ vertices, and each edge has capacity $1$. Take $n\ge 4$ and write $f_H$ for cut capacity in $H$. Two sources against a singleton force $f_H(\{v\})=n-1$ for every $v$, since only the singleton shore minimizes in $G$. For each pair $S=\{u,v\}$ take a disjoint pair $T$. Then $f_H(S)\ge\lambda_H(S,T)=2n-4$. Hence $w_H(uv)=n-1-f_H(S)/2\le 1$. Each vertex has weighted degree $n-1$ with only $n-1$ possible neighbors, so every pair has weight $1$.
