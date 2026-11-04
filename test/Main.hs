{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main where

import Control.Exception (bracket)
import Control.Monad (foldM, forM, forM_)
import qualified Data.ByteString as BS
import qualified Data.MSSMT.Aggregate as MA
import qualified Data.MSSMT.LMDB.Aggregate as LA
import qualified Data.MSSMT.LMDB.Split as LS
import qualified Data.MSSMT.Split as MS
import Data.Word (Word32, Word64)
import Prelude hiding (lookup)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Tasty
import qualified Test.Tasty.QuickCheck as Q

main :: IO ()
main = defaultMain $ testGroup "mssmt-lmdb" [
    properties "split" split_ops
  , properties "aggregate" aggregate_ops
  ]

-- stores ---------------------------------------------------------------------

-- a store and an in-memory tree under one scheme
data Ops s t m p = Ops {
    o_open        :: FilePath -> IO s
  , o_close       :: s -> IO ()
  , o_tree        :: s -> BS.ByteString -> t
  , o_root        :: t -> IO MS.Commitment
  , o_insert      :: t -> MS.Key -> BS.ByteString -> Word64
                  -> IO (Maybe MS.Commitment)
  , o_insert_many :: t -> [(MS.Key, BS.ByteString, Word64)]
                  -> IO (Maybe MS.Commitment)
  , o_delete      :: t -> MS.Key -> IO MS.Commitment
  , o_lookup      :: t -> MS.Key -> IO (Maybe (BS.ByteString, Word64))
  , o_prove       :: t -> MS.Key -> IO p
  , m_empty       :: m
  , m_insert      :: MS.Key -> BS.ByteString -> Word64 -> m -> Maybe m
  , m_insert_many :: [(MS.Key, BS.ByteString, Word64)] -> m -> Maybe m
  , m_delete      :: MS.Key -> m -> m
  , m_lookup      :: MS.Key -> m -> Maybe (BS.ByteString, Word64)
  , m_root        :: m -> MS.Commitment
  , m_prove       :: MS.Key -> m -> p
  }

flags :: LS.EnvFlags
flags = LS.defaultEnvFlags {
    LS.envMapSize = 64 * 1024 * 1024
  , LS.envNoSubdir = True
  , LS.envNoSync = True
  }

split_ops :: Ops LS.Store LS.Tree MS.Tree MS.Proof
split_ops = Ops {
    o_open = \p -> LS.open p flags
  , o_close = LS.close
  , o_tree = LS.tree
  , o_root = LS.root
  , o_insert = LS.insert
  , o_insert_many = LS.insert_many
  , o_delete = LS.delete
  , o_lookup = LS.lookup
  , o_prove = LS.prove
  , m_empty = MS.empty
  , m_insert = MS.insert
  , m_insert_many = MS.insert_many
  , m_delete = MS.delete
  , m_lookup = MS.lookup
  , m_root = MS.root
  , m_prove = MS.prove
  }

aggregate_ops :: Ops LA.Store LA.Tree MA.Tree MA.Proof
aggregate_ops = Ops {
    o_open = \p -> LA.open p flags
  , o_close = LA.close
  , o_tree = LA.tree
  , o_root = LA.root
  , o_insert = LA.insert
  , o_insert_many = LA.insert_many
  , o_delete = LA.delete
  , o_lookup = LA.lookup
  , o_prove = LA.prove
  , m_empty = MA.empty
  , m_insert = MA.insert
  , m_insert_many = MA.insert_many
  , m_delete = MA.delete
  , m_lookup = MA.lookup
  , m_root = MA.root
  , m_prove = MA.prove
  }

-- a fresh temporary path for a store, removed afterwards
with_path :: (FilePath -> IO a) -> IO a
with_path = bracket fresh clean where
  fresh = do
    tmp <- getTemporaryDirectory
    bracket (openTempFile tmp "mssmt-lmdb.mdb") (hClose . snd) (pure . fst)
  clean path = do
    removeFile path
    removeFile (path <> "-lock")

-- a fresh store, closed and removed afterwards
with_store :: Ops s t m p -> (s -> IO a) -> IO a
with_store Ops {..} act = with_path $ \path ->
  bracket (o_open path) o_close act

-- operations -----------------------------------------------------------------

data Op =
    Insert !MS.Key !BS.ByteString !Word64
  | Delete !MS.Key
  | Many [(MS.Key, BS.ByteString, Word64)]
  deriving Show

-- operations at keys sharing a random prefix, so that their paths share
-- up to 256 levels, and keys recur
data Ops' = Ops' [MS.Key] [Op]
  deriving Show

gen_key :: BS.ByteString -> Q.Gen MS.Key
gen_key pre =
  fmap ((pre <>) . BS.pack) (Q.vector (32 - BS.length pre))
    `Q.suchThatMap` MS.key

instance Q.Arbitrary Ops' where
  arbitrary = do
    pre <- BS.pack <$> (Q.chooseInt (0, 32) >>= Q.vector)
    ks <- Q.listOf1 (gen_key pre)
    let leaf = (,,) <$> Q.elements ks
          <*> Q.oneof [pure mempty, fmap BS.pack (Q.listOf1 Q.arbitrary)]
          <*> Q.oneof [pure 0, fmap fromIntegral (Q.arbitrary :: Q.Gen Word32)]
        op = Q.frequency [
            (4, (\(k, v, s) -> Insert k v s) <$> leaf)
          , (2, Delete <$> Q.elements ks)
          , (1, Many <$> Q.listOf leaf)
          ]
    Ops' ks <$> Q.listOf op
  shrink (Ops' ks os) = Ops' ks <$> Q.shrinkList (const []) os

-- apply an operation to a stored tree
run :: Ops s t m p -> t -> Op -> IO ()
run Ops {..} t op = case op of
  Insert k v s -> () <$ o_insert t k v s
  Delete k -> () <$ o_delete t k
  Many kvs -> () <$ o_insert_many t kvs

-- apply an operation to a stored tree and an in-memory one, returning
-- the new in-memory tree and whether their roots agree
step :: Ops s t m p -> t -> m -> Op -> IO (m, Bool)
step Ops {..} t m op = case op of
  Insert k v s -> do
    r <- o_insert t k v s
    pure $ case m_insert k v s m of
      Nothing -> (m, r == Nothing)
      Just m' -> (m', r == Just (m_root m'))
  Delete k -> do
    r <- o_delete t k
    let m' = m_delete k m
    pure (m', r == m_root m')
  Many kvs -> do
    r <- o_insert_many t kvs
    pure $ case m_insert_many kvs m of
      Nothing -> (m, r == Nothing)
      Just m' -> (m', r == Just (m_root m'))

-- properties -----------------------------------------------------------------

properties
  :: (Eq p, Show p) => String -> Ops s t m p -> TestTree
properties name o@Ops {..} = testGroup name [
    Q.testProperty "stored trees agree with in-memory ones" $
      \(Ops' ks os) -> Q.ioProperty $ with_store o $ \st -> do
        let t = o_tree st "tree"
        (m, ok) <- foldM (\(m, ok) op -> do
          (m', ok') <- step o t m op
          pure (m', ok && ok')) (m_empty, True) os
        r <- o_root t
        ls <- forM ks (o_lookup t)
        ps <- forM ks (o_prove t)
        pure $ Q.conjoin [
            Q.counterexample "roots" (ok Q..&&. r Q.=== m_root m)
          , Q.counterexample "lookups" (ls Q.=== fmap (`m_lookup` m) ks)
          , Q.counterexample "proofs" (ps Q.=== fmap (`m_prove` m) ks)
          ]

  , Q.testProperty "trees persist across reopening" $
      \(Ops' ks os) -> Q.ioProperty $ with_path $ \path -> do
        (r, ls) <- bracket (o_open path) o_close $ \st -> do
          let t = o_tree st "tree"
          forM_ os (run o t)
          (,) <$> o_root t <*> forM ks (o_lookup t)
        (r', ls') <- bracket (o_open path) o_close $ \st -> do
          let t = o_tree st "tree"
          (,) <$> o_root t <*> forM ks (o_lookup t)
        pure (r' Q.=== r Q..&&. ls' Q.=== ls)

  , Q.testProperty "named trees are independent" $
      \(Ops' _ os) (Ops' _ os') -> Q.ioProperty $ with_store o $ \st -> do
        let a = o_tree st "a"
            b = o_tree st "b"
        forM_ os (run o a)
        ra <- o_root a
        forM_ os' (run o b)
        ra' <- o_root a
        pure (ra' Q.=== ra)
  ]
