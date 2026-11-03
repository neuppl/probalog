### Example of Magic set transformation

Consider the example program:

```
% Facts
Edge("a", "b").  Edge("b", "c").  Edge("c", "d").  Edge("x", "y").

% Rules
Reach(p, q) :- Edge(p, q).
Reach(p, r) :- Reach(p, q), Edge(q, r).

% Query
? Reach("a", "c").
```

1. We add a `Magic_{predicate}` fact for each query that is made. In this example, we add the magic fact `Magic_Reach("a", "b")`, encoding that we care about deriving new `Reach` facts if they derive exactly `Reach("a", "b")` with those arguments.

2. To enforce this, we rewrite the `Reach` producing rules to require the magic predicate for the rule to fire.

The base rule becomes `Reach(p, q) :- Magic_Reach(p,q), Edge(p, q).`

The recursive rule becomes `Reach(p, r) :- Magic_Reach(p, r), Reach(p, q), Edge(q, r).`

This ensures that we cannot derive `Reach` facts unless we already have the corresponding `Magic_Reach` fact (unless we explicitly mark it as a fact we care about deriving).

3. Since the second `Reach` rule requires a recursive `Reach(p, q)` fact, we also care about deriving the relevant recursive `Reach` facts. ie. We want to generate new magic facts dynamically. To do this, we must add a new rule that generates new magic facts. We do this by examining the original `Reach` rule. We see that to derive `Reach (p, r)`, we need `Reach (p, q)` in the rule body.

However, notice that `q` is not bound to anything in particular in `Reach (p, q)`. We know `p` must be the first argument of the derived fact `Reach (p, r)`, but `q` has no relevance to the derived fact (it is unbound).

Essentially, this means that to derive `Reach (p, r)`, we care about deriving all potential facts `Reach (p, *)` where _ can be anything. So, we add the rule `Magic_Reach(p, _) :- Magic_Reach (p, r)`. This is read as "If we care about deriving the fact `Reach (p, r)`, then we also care about deriving facts `Reach (p, \*)`".

This example is a trivial case where the Magic rule is very straightforward, but there are examples, for example in the `sg` example, where the rule is more interesting.

Another detail: We must also create rule copies that match `*` separately, since datalog doesn't match _ for us, so we add a rule copy for each initial rule that particularly matches on `Magic_Reach (p, _)`.

The entire transformed program then becomes:

```
Edge("a", "b").  Edge("b", "c").  Edge("c", "d").  Edge("x", "y").
Magic_Reach("a", "c").

Magic_Reach(p, *) :- Magic_Reach(p, r).

Reach(p, q) :- Magic_Reach(p, q), Edge(p, q).
Reach(p, r) :- Magic_Reach(p, r), Reach(p, q), Edge(q, r).
Reach(p, q) :- Magic_Reach(p, *), Edge(p, q).
Reach(p, r) :- Magic_Reach(p, *), Reach(p, q), Edge(q, r).
```

This encodes that we care about finding derivations for `Reach("a", "c")`, and encodes the form of intermediate `Reach` facts we care about deriving (ie `Reach("a", *)`), enforces that we only ever derive these facts. This means facts like `Reach ("b", "c")`, for example, never get derived at all.

What about probabilities?
For `Magic_{}` facts, we ignore their guards, and it is always a constant `true`. It doesn't matter because all it encodes is that we care about deriving the corresponding fact, and there is no probability associated there. We also explicitly avoid building guards for magic rules, as this is not required. We also avoid using the base `Magic_{}` fact(s) that we generate directly from the queries to perform the variable ordering heuristic, since no variables are actually created for magic facts.
