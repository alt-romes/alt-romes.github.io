---

title: "Using 4016017 threads and asynchronous exceptions to solve ADC1.1"

tags: haskell concurrency advent-of-code
description: "A cursed solution to Advent of Code 1.1 which yields surprisingly
              good insights about Haskell asynchronous exceptions and (interruptible) masking"

toc: false

---

Once in a while I feel like doing something silly.

So... here's a solution to the first and easiest Advent of Code challenge using
$O(n^2)$ threads and asynchronous exceptions, interruptible masking, and even
IO-fixpoints.

Beware! The Haskell in this post is not for the faint of heart.

# The obvious solution

To get the problem statement out of the way, here's my one-liner solution:

```hs
import Data.List
main = print . product . map (read . head) . take 3 . reverse
             . sortOn length . group . sort . lines =<< readFile "i"
```

The input is given in a file I called `i`, and it's just a list of numbers like:

```txt
100
222
300
222
400
```

In this list, the number occurring more often is `222`, which occurs twice. The
problem is simply to take the three numbers occurring more often and taking
their product. The "official" input has 2004 lines.

This solution should be easy to read, even for non-Haskellers. Just read it
from right to left starting with `readFile "i"` (because `f . g` stands for
function composition, i.e. `(\x -> f(g(x)))`).

# Let's get crazy

Now, let's try to do the same thing, but as cursed as possible. Can we
write this program without `group`-ing and `sort`-ing entirely, nor using maps
or other `Ord`-ered data structures at all? And it must be wicked.

I had a few good laughs to finally end up with the following monstrosity. It
will work roughly like this:

1. Spawn a thread off of main for every number in the input (for a total of 2004 workers).

![Fig 1. Spawn](/images/using-threads-and-asynchronous-exceptions/1-spawn.svg)

2. Throw an asynchronous exception from each thread to all the others
   announcing each thread's thread-id and input number.

   Asynchronous exceptions^[["Asynchronous Exceptions in Haskell" by The Simons et. all](https://dl.acm.org/doi/epdf/10.1145/381694.378858)]
   are essentially a Haskell-only feature that allows a thread to throw
   exceptions to another thread. This allows us to define combinators like
   `timeout` at the library level as well as create our own composable
   concurrency abstractions like
   [`async`](https://hackage.haskell.org/package/async). Or, you know, to
   implement a full-blown Erlang-style actor framework^[["An Exceptional Actor System (Functional Pearl)" by Patrick and Lindsey](https://dl.acm.org/doi/epdf/10.1145/3609026.3609728)].
   Your mileage may vary.

![Fig 2. Throw](/images/using-threads-and-asynchronous-exceptions/2-throw.svg)

3. Catch all exceptions thrown to each thread and accumulate a list of the
   threads which have the same number as you.

![Fig 3. Accumulate](/images/using-threads-and-asynchronous-exceptions/3-accumulate.svg)

4. For all threads with the same number, elect a leader, and the leader throws
   to the main thread its number after sleeping an amount proportional to the
   occurrences.

![Fig 4. Elect](/images/using-threads-and-asynchronous-exceptions/4-elect.svg)

5. The main thread catches each number thrown to it and prepends to a list. The
   last three numbers to arrive will be at the head of the list and will be the
   three with most occurrences (the leader of the number with more occurrences
   will have slept for more time, and thus sent its number later: the infamous
   *sleep sort*)

![Fig 5. Collect](/images/using-threads-and-asynchronous-exceptions/5-collect.svg)

# The devil is in the deadlocks

And also in making sure the threads don't just abort when they receive an


# Conclusion

Here's the full code:

```haskell
{-# LANGUAGE RecursiveDo, ViewPatterns, DeriveAnyClass #-}
import GHC.Conc.Sync
import System.IO
import Data.IORef
import Control.Monad
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception

data N = N ThreadId Int deriving (Show, Exception)

interruptibly_wait = threadDelay 200_000_000_000

catchN :: Exception e => (e -> IO ()) -> (forall a. IO a -> IO a) -> [ThreadId] -> IO ()
catchN handle unmask xs = do
  count <- newIORef 0
  let what e = do
        modifyIORef count (+1)
        handle e
        c <- readIORef count
        unless (c == length xs)
          (unmask interruptibly_wait)
  foldr (const (`catch` what)) (unmask interruptibly_wait) xs

go :: ThreadId -> [ThreadId] -> String -> (forall a. IO a -> IO a) -> IO ()
go mid ws (read -> n) unmask = do -- already masked uninterruptible b.c. forkIO inherits it
  me  <- myThreadId
  ref <- newIORef []
  let what (N f m) | m == n = modifyIORef ref (f:)
                   | otherwise = pure ()

  mapM_ (forkIO {- throwTo will block throwing to uninterruptibly masked workers -} . (`throwTo` N me n)) ws
  catchN what unmask ws

  friends <- filter (/= me) <$> readIORef ref
  putStrLn $ "Worker " ++ show me ++ " has n friends " ++ show (length friends)
  let leader = all (\f -> fromThreadId f < fromThreadId me) friends
  when leader $ do
    mapM (\_ -> throwTo mid (N me 0){-to match expected-}) friends
    threadDelay ((length friends + 1)*1_000_000)
    throwTo mid (N me n)

main = uninterruptibleMask $ \unmask -> mdo
  mid <- myThreadId
  ts  <- mapM (\t -> forkIOWithUnmask (go mid ts t)) . lines =<< readFile "i"

  whack <- newIORef []
  let tahw (N _ m) = modifyIORef whack (m:)

  catchN tahw unmask ts

  values <- readIORef whack
  print . product . take 3 $ values
```

*Note: this, and all the code, was written fully by me, human.*
