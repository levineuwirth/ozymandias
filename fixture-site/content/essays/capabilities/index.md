---
title: Capabilities
date: 2026-02-10
abstract: >-
  The full profile's essay: what a site has only with its switches on, each
  in a section of its own, from $\pi$ on.
tags: [notes]
viz: true
dingbat: fleuron
status: Working
confidence: 70
importance: 3
evidence: 2
scope: broad
novelty: moderate
practicality: low
peer-status: under-review
result-shape: mixed
---

## Math

Euler's identity inline, $e^{i\pi} + 1 = 0$, and a sum as a display:

$$\sum_{k=0}^{n} \binom{n}{k} = 2^n$$

Five more, so that the gallery has equations to step through: a series, an
integral, a limit, a product and a matrix.

$$\sum_{k=1}^{\infty} \frac{1}{k^2} = \frac{\pi^2}{6}$$

$$\int_{-\infty}^{\infty} e^{-x^2}\,dx = \sqrt{\pi}$$

$$\lim_{n \to \infty} \left(1 + \frac{1}{n}\right)^n = e$$

$$\prod_{k=1}^{n} k = n!$$

$$\begin{pmatrix} a & b \\ c & d \end{pmatrix}^{-1} = \frac{1}{ad - bc} \begin{pmatrix} d & -b \\ -c & a \end{pmatrix}$$

## Code

A block in a named language:

```python
def double(n):
    return 2 * n
```

## Figures

A static figure, whose caption has math:

::: {.figure script="figures/line.py" caption="A line drawn in black, and $y = x$."}
:::

An interactive one, which loads Vega:

::: {.visualization script="figures/chart.py" caption="Three points, joined."}
:::

## Source references

Inline code naming a file the site publishes, `data/bibliography.bib`, links
to it, and so does [its link to the repository](https://git.example.org/author/site/src/branch/main/data/bibliography.bib),
and one an author marked, [the same file](https://git.example.org/author/site/src/branch/main/data/bibliography.bib){.source-ref data-source-path="data/bibliography.bib"}.
Inline code naming one of the engine's files, `build/Site.hs`, links to the
engine's repository instead, which holds it, and so does [a link to the
site's](https://git.example.org/author/site/src/branch/main/build/Site.hs).

## A code reference

[The fixture's README](https://github.com/example/fixture/blob/0123456789abcdef0123456789abcdef01234567/README.md)
has a snapshot (code-refs/, as tools/code-refs.py would leave it).

## A paper

[The fixture paper](/essays/capabilities/paper.pdf) is cited too [@delta2026],
and embedded from its first page:

{{pdf:/essays/capabilities/paper.pdf#1}}

## A score fragment

The motif the [[Short Page]] mentions, as the music switch inlines it.

::: {.score-fragment score-name="Motif" score-caption="A two-bar motif."}
![](figures/motif.svg)
:::
