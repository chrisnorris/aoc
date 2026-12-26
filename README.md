### aoc solutions 2020 - 2025
e.g.
```bash
stack build
stack repl src/AOC/Y2024/Day2.hs
```

Install via *[The Haskell Tool Stack](https://docs.haskellstack.org/en/stable/install_and_upgrade/)*

### lens tests
```bash
stack Lens.hs
```
results:
```haskell
Hspec.Lens Expectations
  (<|) :: Cons s s a a => a -> s -> s -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--124- [✔]
  (|>) :: Snoc s s a a => s -> a -> s -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-124--62- [✔]
  1(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.. [✔]
  2(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.. [✔]
  3(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.. [✔]
  (^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.. [✔]
  1(^?) :: s -> Getting (First a) s a -> Maybe a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--63- [✔]
  2(^?) :: s -> Getting (First a) s a -> Maybe a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--63- [✔]
  (^?!) :: s -> Getting (Endo a) s a -> a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--63--33- [✔]
  (^@..) :: s -> IndexedGetting i (Endo [(i, a)]) s a -> [(i, a)] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64-.. [✔]
  (^@?) :: s -> IndexedGetting i (Endo (Maybe (i, a))) s a -> Maybe (i, a) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64--63- [✔]
  (^@?!) :: s -> IndexedGetting i (Endo (i, a)) s a -> (i, a) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64--63--33- [✔]
  (^.) :: s -> Getting a s a -> a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-. [✔]
  (<.) :: Indexable i p => (Indexed i s t -> r) -> ((a -> b) -> s -> t) -> p a b -> r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60-. [✔]
  (.>) :: (st -> r) -> (kab -> st) -> kab -> r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:.-62- [✔]
  (<.>) :: Indexable (i, j) p => (Indexed i s t -> r) -> (Indexed j a b -> s -> t) -> p a b -> r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60-.-62- [✔]
  (<>~) :: Monoid a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--62--126- [✔]
  (%@=) :: MonadState s m => AnIndexedSetter i s s a b -> (i -> a -> b) -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--64--61- [✔]
  allOf :: Getting All s a -> (a -> Bool) -> s -> Bool [✔]
  to :: (Profunctor p, Contravariant f) => (s -> a) -> Optic' p f s a [✔]
  to :: (Profunctor p, Contravariant f) => (s -> a) -> Optic' p f s a [✔]
  to :: (Profunctor p, Contravariant f) => (s -> a) -> Optic' p f s a [✔]
  view :: Control.Monad.Reader.Class.MonadReader s m => Getting a s a -> m a [✔]
  prefixed :: (Eq a, Choice p, Applicative f) => [a] -> p [a] (f [a]) -> p [a] (f [a]) [✔]
  prefixed :: (Eq a, Choice p, Applicative f) => [a] -> p [a] (f [a]) -> p [a] (f [a]) [✔]
  prefixed :: (Eq a, Choice p, Applicative f) => [a] -> p [a] (f [a]) -> p [a] (f [a]) [✔]
  iterated :: Data.Functor.Bind.Class.Apply f => (a -> a) -> LensLike' f a a [✔]
  flipped :: (Profunctor p, Functor f) => p (b -> a -> c) (f (b' -> a' -> c')) -> p (a -> b -> c) (f (a' -> b' -> c')) [✔]
  from :: (Profunctor p, Functor f) => AnIso s t a b -> p t (f s) -> p b (f a) [✔]
  non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a)) [✔]
  non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a)) [✔]
  non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a)) [✔]
  flipped :: (Profunctor p, Functor f) => p (b -> a -> c) (f (b' -> a' -> c')) -> p (a -> b -> c) (f (a' -> b' -> c')) [✔]

Finished in 0.0035 seconds
33 examples, 0 failures
```
