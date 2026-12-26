module Part4.Tasks where

import Util(notImplementedYet)

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist = foldl (:<) REmpty

showsPrecR :: Show a => Int -> ReverseList a -> ShowS
showsPrecR _ REmpty = showString "[]"
showsPrecR _ (xs :< x) = go xs . shows x . showChar ']'
  where
    go REmpty = showChar '['
    go (ys :< y) = go ys . shows y . showChar ','

eqReverseList, neqReverseList :: Eq a => ReverseList a -> ReverseList a -> Bool
eqReverseList REmpty REmpty = True
eqReverseList (xs :< x) (ys :< y) = x == y && eqReverseList xs ys
eqReverseList _ _ = False

neqReverseList REmpty REmpty = False
neqReverseList (xs :< x) (ys :< y) = x /= y || neqReverseList xs ys
neqReverseList _ _ = True

concatR :: ReverseList a -> ReverseList a -> ReverseList a
concatR ys REmpty = ys
concatR ys (xs :< x) = (concatR ys xs) :< x

fmapR :: (a -> b) -> ReverseList a -> ReverseList b
fmapR f REmpty = REmpty
fmapR f (xs :< x) = fmapR f xs :< (f x)


-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    showsPrec = showsPrecR
    show x = showsPrec 0 x ""

instance Eq a => Eq (ReverseList a) where
    (==) = eqReverseList
    (/=) = neqReverseList

instance Semigroup (ReverseList a) where
    (<>) = concatR

instance Monoid (ReverseList a) where
    mempty = REmpty

instance Functor ReverseList where
    fmap = fmapR

instance Applicative ReverseList where
    pure = (REmpty :<)

    REmpty <*> _ = REmpty
    (fs :< f) <*> xs = (fs <*> xs) <> fmap f xs

instance Monad ReverseList where
    REmpty >>= _ = REmpty
    (xs :< x) >>= f = (xs >>= f) <> f x
