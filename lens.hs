#!/usr/bin/env stack
{- stack script
      --resolver lts-24.72 --install-ghc
      --package lens
      --package hspec
      --package hspec-expectations-lens
      --package containers
-}

import Control.Lens
import Data.List.Lens
import Data.Map.Strict as Map
import Data.Set as Set
import Test.Hspec.Lens

main = hspec $ do
  let rightStringMock = Right "TestLensOperators" :: Either Int String
  let leftIntMock = Left 100 :: Either Int Int
  let mapMock = Map.fromSet (`replicate` 'a') (Set.fromList [3, 5])
  let nestedMap = (fmap Map.fromList . Map.fromList) [(1, [(10, "one,ten"), (20, "one,twenty")]), (2, [(30, "two,thirty"), (40, "two,forty")])]

  describe "Hspec.Lens Expectations" $ do
    it "(<|) :: Cons s s a a => a -> s -> s -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--124-" $
      1 <| [2 .. 10] `shouldBe` [1 .. 10]
    it "(|>) :: Snoc s s a a => s -> a -> s -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-124--62-" $
      [1 .. 9] |> 10 `shouldBe` [1 .. 10]
    it "1(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.." $
      [('1', 0), ('2', 1)] `shouldPreview` '1' `through` (traverse . _1)
    it "2(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.." $
      [('1', 0), ('2', 1)] `shouldList` ['1', '2'] `through` (traverse . _1)
    it "3(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.." $
      [('1', 0), ('2', 1)] ^.. (traverse . _1) `shouldBe` ['1', '2']
    it "(^..) :: s -> Getting (Endo [a]) s a -> [a] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-.." $
      [Right "1", Right "2"] ^.. below _Right `shouldBe` [["1", "2"]]
    it "1(^?) :: s -> Getting (First a) s a -> Maybe a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--63-" $
      [1 .. 10] ^? traverse `shouldBe` Just 1
    it "2(^?) :: s -> Getting (First a) s a -> Maybe a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--63-" $
      (1, 2) ^? _1 `shouldBe` Just 1
    it "(^?!) :: s -> Getting (Endo a) s a -> a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--63--33-" $
      (1, 2) ^?! _2 `shouldBe` 2
    it "(^@..) :: s -> IndexedGetting i (Endo [(i, a)]) s a -> [(i, a)] -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64-.." $
      mapMock ^@.. folded `shouldBe` [(0, "aaa"), (1, "aaaaa")]
    it "(^@?) :: s -> IndexedGetting i (Endo (Maybe (i, a))) s a -> Maybe (i, a) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64--63-" $
      mapMock ^@? folded `shouldBe` Just (0, "aaa")
    it "(^@?!) :: s -> IndexedGetting i (Endo (i, a)) s a -> (i, a) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64--63--33-" $
      mapMock ^@?! folded `shouldBe` (0, "aaa")
    it "(^.) :: s -> Getting a s a -> a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94-." $
      (1, 2) ^. _1 `shouldBe` 1
    --it "(^@.) :: s -> IndexedGetting i (i, a) s a -> (i, a) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--64-." $
    --        (1,2) `shouldView` 1 `through` _1
    it "(<.) :: Indexable i p => (Indexed i s t -> r) -> ((a -> b) -> s -> t) -> p a b -> r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60-." $
      nestedMap ^.. (itraversed <. itraversed) . withIndex `shouldBe` [(1, "one,ten"), (1, "one,twenty"), (2, "two,thirty"), (2, "two,forty")]
    it "(.>) :: (st -> r) -> (kab -> st) -> kab -> r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:.-62-" $
      nestedMap ^.. (itraversed .> itraversed) . withIndex `shouldBe` [(10, "one,ten"), (20, "one,twenty"), (30, "two,thirty"), (40, "two,forty")]
    it "(<.>) :: Indexable (i, j) p => (Indexed i s t -> r) -> (Indexed j a b -> s -> t) -> p a b -> r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60-.-62-" $
      nestedMap ^.. (itraversed <.> itraversed) . withIndex `shouldBe` [((1, 10), "one,ten"), ((1, 20), "one,twenty"), ((2, 30), "two,thirty"), ((2, 40), "two,forty")]
    -- it "(%%~) :: LensLike f s t a b -> (a -> f b) -> s -> f t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "( #%%~ ) :: Functor f => ALens s t a b -> (a -> f b) -> s -> f t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-35--37--37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(%%=) :: MonadState s m => Over p ((,) r) s s a b -> p a (r, b) -> m r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--37--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(&) :: a -> (a -> b) -> b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-38-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(&~) :: s -> State s a -> s -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-38--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(&&~) :: ASetter s t Bool Bool -> Bool -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-38--38--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<&>) :: Functor f => f a -> (a -> b) -> f b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--38--62-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(??) :: Functor f => f (a -> b) -> a -> f b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-63--63-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<%~) :: LensLike ((,) b) s t a b -> (a -> b) -> s -> (b, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%~) :: LensLike ((,) a) s t a b -> (a -> b) -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<+~) :: Num a => LensLike ((,) a) s t a a -> a -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--43--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<+~) :: Num a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--43--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<-~) :: Num a => LensLike ((,) a) s t a a -> a -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--45--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<-~) :: Num a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--45--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<*~) :: Num a => LensLike ((,) a) s t a a -> a -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<*~) :: Num a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<//~) :: Fractional a => LensLike ((,) a) s t a a -> a -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--47--47--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<//~) :: Fractional a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--47--47--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<^~) :: (Num a, Integral e) => LensLike ((,) a) s t a a -> e -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^~) :: (Num a, Integral e) => LensLike' ((,) a) s a -> e -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<^^~) :: (Fractional a, Integral e) => LensLike ((,) a) s t a a -> e -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--94--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^^~) :: (Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<**~) :: Floating a => LensLike ((,) a) s t a a -> a -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--42--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<**~) :: Floating a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<||~) :: LensLike ((,) Bool) s t Bool Bool -> Bool -> s -> (Bool, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--124--124--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<||~) :: LensLike' ((,) Bool) s Bool -> Bool -> s -> (Bool, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--124--124--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<&&~) :: LensLike ((,) Bool) s t Bool Bool -> Bool -> s -> (Bool, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--38--38--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<&&~) :: LensLike' ((,) Bool) s Bool -> Bool -> s -> (Bool, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--38--38--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%~) :: LensLike ((,) a) s t a b -> (a -> b) -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<.~) :: LensLike ((,) a) s t a b -> b -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60-.-126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<+~) :: Num a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--43--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<-~) :: Num a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--45--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<*~) :: Num a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<//~) :: Fractional a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--47--47--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^~) :: (Num a, Integral e) => LensLike' ((,) a) s a -> e -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^^~) :: (Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<**~) :: Floating a => LensLike' ((,) a) s a -> a -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<||~) :: LensLike' ((,) Bool) s Bool -> Bool -> s -> (Bool, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--124--124--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<&&~) :: LensLike' ((,) Bool) s Bool -> Bool -> s -> (Bool, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--38--38--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<<>~) :: Monoid r => LensLike' ((,) r) s r -> r -> s -> (r, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--60--62--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<%=) :: MonadState s m => LensLike ((,) b) s s a b -> (a -> b) -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--37--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%=) :: (Strong p, MonadState s m) => Over p ((,) a) s s a b -> p a b -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<+=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--43--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<+=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--43--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<-=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--45--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<-=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--45--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<*=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<*=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<//=) :: (MonadState s m, Fractional a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--47--47--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<//=) :: (MonadState s m, Fractional a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--47--47--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<^=) :: (MonadState s m, Num a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^=) :: (MonadState s m, Num a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<^^=) :: (MonadState s m, Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--94--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^^=) :: (MonadState s m, Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<**=) :: (MonadState s m, Floating a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--42--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<**=) :: (MonadState s m, Floating a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<||=) :: MonadState s m => LensLike' ((,) Bool) s Bool -> Bool -> m Bool -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--124--124--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<||=) :: MonadState s m => LensLike' ((,) Bool) s Bool -> Bool -> m Bool -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--124--124--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<&&=) :: MonadState s m => LensLike' ((,) Bool) s Bool -> Bool -> m Bool -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--38--38--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<&&=) :: MonadState s m => LensLike' ((,) Bool) s Bool -> Bool -> m Bool -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--38--38--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%=) :: (Strong p, MonadState s m) => Over p ((,) a) s s a b -> p a b -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<.=) :: MonadState s m => LensLike ((,) a) s s a b -> b -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60-.-61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<+=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--43--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<-=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--45--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<*=) :: (MonadState s m, Num a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<//=) :: (MonadState s m, Fractional a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--47--47--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^=) :: (MonadState s m, Num a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^^=) :: (MonadState s m, Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<**=) :: (MonadState s m, Floating a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--42--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<||=) :: MonadState s m => LensLike' ((,) Bool) s Bool -> Bool -> m Bool -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--124--124--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<&&=) :: MonadState s m => LensLike' ((,) Bool) s Bool -> Bool -> m Bool -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--38--38--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<<>=) :: (MonadState s m, Monoid r) => LensLike' ((,) r) s r -> r -> m r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--60--62--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<~) :: MonadState s m => ALens s s a b -> m b -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<>~) :: Monoid m => LensLike ((,) m) s t m m -> m -> s -> (m, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--62--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<<>~) :: Monoid r => LensLike' ((,) r) s r -> r -> s -> (r, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--60--62--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<>=) :: (MonadState s m, Monoid r) => LensLike' ((,) r) s r -> r -> m r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--62--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<<>=) :: (MonadState s m, Monoid r) => LensLike' ((,) r) s r -> r -> m r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--60--62--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<%@~) :: Over (Indexed i) ((,) b) s t a b -> (i -> a -> b) -> s -> (b, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--37--64--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%@~) :: Over (Indexed i) ((,) a) s t a b -> (i -> a -> b) -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--64--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%@~) :: Over (Indexed i) ((,) a) s t a b -> (i -> a -> b) -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--64--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(%%@~) :: IndexedLensLike i f s t a b -> (i -> a -> f b) -> s -> f t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--37--64--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(%%@=) :: MonadState s m => IndexedLensLike i ((,) r) s s a b -> (i -> a -> (r, b)) -> m r -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--37--64--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<%@=) :: MonadState s m => IndexedLensLike i ((,) b) s s a b -> (i -> a -> b) -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--37--64--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%@=) :: MonadState s m => IndexedLensLike i ((,) a) s s a b -> (i -> a -> b) -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--64--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<%@=) :: MonadState s m => IndexedLensLike i ((,) a) s s a b -> (i -> a -> b) -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--37--64--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(^#) :: s -> ALens s t a b -> a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--35-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<#%~) :: ALens s t a b -> (a -> b) -> s -> (b, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--35--37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<#%=) :: MonadState s m => ALens s s a b -> (a -> b) -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--35--37--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<#~) :: ALens s t a b -> b -> s -> (b, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--35--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<#=) :: MonadState s m => ALens s s a b -> b -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--35--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(...) :: (Applicative f, Plated c) => LensLike f s t c c -> Over p f c c a b -> Over p f s t a b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:..." $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(%~) :: ASetter s t a b -> (a -> b) -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(.~) :: ASetter s t a b -> b -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:.-126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(?~) :: ASetter s t a (Maybe b) -> b -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-63--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<.~) :: ASetter s t a b -> b -> s -> (b, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60-.-126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<.~) :: LensLike ((,) a) s t a b -> b -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60-.-126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<?~) :: ASetter s t a (Maybe b) -> b -> s -> (b, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--63--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(+~) :: Num a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-43--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(*~) :: Num a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(-~) :: Num a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-45--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(//~) :: Fractional a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-47--47--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(^~) :: (Num a, Integral e) => ASetter s t a a -> e -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(^^~) :: (Fractional a, Integral e) => ASetter s t a a -> e -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^^~) :: (Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> s -> (a, s) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--94--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(**~) :: Floating a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-42--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<**~) :: Floating a => LensLike ((,) a) s t a a -> a -> s -> (a, t) -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--42--42--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(||~) :: ASetter s t Bool Bool -> Bool -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-124--124--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(&&~) :: ASetter s t Bool Bool -> Bool -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-38--38--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(.=) :: MonadState s m => ASetter s s a b -> b -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:.-61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(%=) :: MonadState s m => ASetter s s a b -> (a -> b) -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(?=) :: MonadState s m => ASetter s s a (Maybe b) -> b -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-63--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(+=) :: (MonadState s m, Num a) => ASetter' s a -> a -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-43--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(-=) :: (MonadState s m, Num a) => ASetter' s a -> a -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-45--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(*=) :: (MonadState s m, Num a) => ASetter' s a -> a -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(//=) :: (MonadState s m, Fractional a) => ASetter' s a -> a -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-47--47--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(^=) :: (MonadState s m, Num a, Integral e) => ASetter' s a -> e -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(^^=) :: (MonadState s m, Fractional a, Integral e) => ASetter' s a -> e -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-94--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<^^=) :: (MonadState s m, Fractional a, Integral e) => LensLike' ((,) a) s a -> e -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60--94--94--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(**=) :: (MonadState s m, Floating a) => ASetter' s a -> a -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-42--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<**=) :: (MonadState s m, Floating a) => LensLike' ((,) a) s a -> a -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--42--42--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(&&=) :: MonadState s m => ASetter' s Bool -> Bool -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-38--38--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(||=) :: MonadState s m => ASetter' s Bool -> Bool -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-124--124--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<~) :: MonadState s m => ASetter s s a b -> m b -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<.=) :: MonadState s m => ASetter s s a b -> b -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60-.-61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<<.=) :: MonadState s m => LensLike ((,) a) s s a b -> b -> m a -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--60-.-61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(<?=) :: MonadState s m => ASetter s s a (Maybe b) -> b -> m b -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--63--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    it "(<>~) :: Monoid a => ASetter s t a a -> a -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--62--126-" $
      (_1 <>~ "hoo" $ ("ya", 2)) `shouldBe` ("yahoo", 2)
    -- it "(<>=) :: (MonadState s m, Monoid a) => ASetter' s a -> a -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-60--62--61-" $
    --         (1,2) `shouldView` 1 `through` _1
    -- it "(%@~) :: AnIndexedSetter i s t a b -> (i -> a -> b) -> s -> t -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--64--126-" $
    --         (1,2) `shouldView` 1 `through` _1
    it "(%@=) :: MonadState s m => AnIndexedSetter i s s a b -> (i -> a -> b) -> m () -- https://hackage.haskell.org/package/lens/docs/Control-Lens-Operators.html#v:-37--64--61-" $
      (1, 2) `shouldView` 1 `through` _1
    it "allOf :: Getting All s a -> (a -> Bool) -> s -> Bool" $
      allOf (folded . _1) (== 1) [(1, 2), (1, 4)] `shouldBe` True
    it "to :: (Profunctor p, Contravariant f) => (s -> a) -> Optic' p f s a" $
      to (!! 3) `view` "abcd" `shouldBe` 'd'
    it "to :: (Profunctor p, Contravariant f) => (s -> a) -> Optic' p f s a" $
      "hello" ^. to head `shouldBe` 'h'
    it "to :: (Profunctor p, Contravariant f) => (s -> a) -> Optic' p f s a" $
      ("abc", 2) ^. (_1 . to length) `shouldBe` 3
    it "view :: Control.Monad.Reader.Class.MonadReader s m => Getting a s a -> m a" $
      view (to (!! 3)) "abcd" `shouldBe` 'd'
    it "prefixed :: (Eq a, Choice p, Applicative f) => [a] -> p [a] (f [a]) -> p [a] (f [a])" $
      prefixed "ya" # "hoo" `shouldBe` "yahoo"
    it "prefixed :: (Eq a, Choice p, Applicative f) => [a] -> p [a] (f [a]) -> p [a] (f [a])" $
      "yahoo" ^. prefixed "ya" `shouldBe` "hoo"
    it "prefixed :: (Eq a, Choice p, Applicative f) => [a] -> p [a] (f [a]) -> p [a] (f [a])" $
      "yahoo" ^? prefixed "ya" `shouldBe` Just "hoo"
    it "iterated :: Data.Functor.Bind.Class.Apply f => (a -> a) -> LensLike' f a a" $
      "ya" ^.. taking 2 (iterated (<> "hoo")) `shouldBe` (prefixed ["ya"] # ["yahoo"])
    it "flipped :: (Profunctor p, Functor f) => p (b -> a -> c) (f (b' -> a' -> c')) -> p (a -> b -> c) (f (a' -> b' -> c'))" $
      ((+) ^. flipped) 3 4 `shouldBe` 7
    it "from :: (Profunctor p, Functor f) => AnIso s t a b -> p t (f s) -> p b (f a)" $
      ((+) ^. from flipped) 4 5 `shouldBe` 9
    it "non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a))" $
      over (non 0) (+ 1) (Just $ -1) `shouldBe` Nothing
    --     it "non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a))" $
    --       shouldBe (Just $ -1 & non 0 %~ (+ 1)) Nothing
    it "non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a))" $
      [1] ^. from (non [1 .. 10]) `shouldBe` Just [1]
    it "non :: (Eq a, Profunctor p, Functor f) => a -> p a (f a) -> p (Maybe a) (f (Maybe a))" $
      3 ^. from (non 3) `shouldBe` Nothing
    it "flipped :: (Profunctor p, Functor f) => p (b -> a -> c) (f (b' -> a' -> c')) -> p (a -> b -> c) (f (a' -> b' -> c'))" $
      ((,) ^. from flipped) 2 3 `shouldBe` (3, 2)