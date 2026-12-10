module Glue.Lib.CollectionsSpec (spec) where

import Data.Hashable (hashWithSalt)
import Data.HashMap.Strict qualified as HM
import Data.HashSet qualified as HS
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Glue.Eval (Eval, apply, eval, runEvalSimple)
import Glue.Lib.Builtin.Quote (quote)
import Glue.IR (IR (..), extractValue, getValueFromIR, hostValue)
import Glue.Lib.Data (dataModule)
import Glue.Lib.Collections (collections)
import Glue.Lib.Collections.Value (CollectionMap, CollectionSet)
import Glue.Module (ModuleInfo (..), envFromModule)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

newtype Key = Key (IR Eval) deriving Show

instance Arbitrary Key where
    arbitrary = Key <$> sized gen
      where
        atom = oneof [Integer <$> arbitrary, Float <$> choose (-1000000,1000000), String . T.pack <$> arbitrary, Symbol . T.pack <$> arbitrary, Bool <$> arbitrary, pure Void, pure $ DottedSymbol "a.b" ["a", "b"]]
        gen n | n <= 0 = atom
              | otherwise = frequency [(5,atom), (1,List <$> resize (min 5 n) (listOf $ gen $ n `div` 3)), (1,Object . M.fromList <$> resize (min 5 n) (listOf $ (,) <$> (T.pack <$> arbitrary) <*> gen (n `div` 3)))]

call :: Text -> [IR Eval] -> IO (IR Eval)
call name args = case lookup name (collections.definitions <> dataModule.definitions) of
    Nothing -> fail $ "Missing export: " <> show name
    Just f -> invoke f args

invoke :: IR Eval -> [IR Eval] -> IO (IR Eval)
invoke f args = runEvalSimple (apply f (fmap (\x -> List [Symbol "quote", x]) args)) [M.singleton "quote" quote] >>= either (fail . show) (pure . fst)

reject :: Text -> [IR Eval] -> Expectation
reject name args = case lookup name (collections.definitions <> dataModule.definitions) of
    Nothing -> expectationFailure "Missing export"
    Just f -> do
        result <- runEvalSimple (apply f (fmap (\x -> List [Symbol "quote",x]) args)) [M.singleton "quote" quote]
        case result of
            Left _ -> pure ()
            Right _ -> expectationFailure "Expected evaluation error"

emptyCollection :: Text -> IO (IR Eval)
emptyCollection name = runEvalSimple (eval $ Symbol name) (envFromModule collections) >>= either (fail . show) (pure . fst)

makeMap :: [(IR Eval, IR Eval)] -> IO (IR Eval)
makeMap xs = call "map-from-list" [List [List [k,v] | (k,v) <- xs]]

makeSet :: [IR Eval] -> IO (IR Eval)
makeSet xs = call "set-from-list" [List xs]

-- Reconstruct equal values with different cached paths and object insertion order.
rebuild :: IR Eval -> IR Eval
rebuild (DottedSymbol name _) = DottedSymbol name []
rebuild (List xs) = List $ fmap rebuild xs
rebuild (Object xs) = Object $ M.fromList $ reverse [(k,rebuild v) | (k,v) <- M.toList xs]
rebuild (Float n) | n == 0 = Float (-n)
rebuild x = x

spec :: Spec
spec = describe "ffi.collections" do
    it "evaluates empty-set and empty-map as empty native collections" do
        s <- emptyCollection "empty-set"
        m <- emptyCollection "empty-map"
        (getValueFromIR s >>= extractValue :: Maybe CollectionSet) `shouldBe` Just HS.empty
        (getValueFromIR m >>= extractValue :: Maybe CollectionMap) `shouldBe` Just HM.empty
        mapM_ (\name -> do
            result <- runEvalSimple (eval $ List [Symbol name]) (envFromModule collections)
            case result of
                Left err -> expectationFailure $ show err
                Right (value, _) -> call "size" [value] `shouldReturn` Integer 0) ["empty-set", "empty-map"]
    prop "evaluating constructors again yields empty collections after updates" $ \(Key key) -> ioProperty do
        s <- emptyCollection "empty-set"
        m <- emptyCollection "empty-map"
        _ <- call "add" [key, s]
        _ <- call "put" [key, Integer 1, m]
        freshSet <- emptyCollection "empty-set"
        freshMap <- emptyCollection "empty-map"
        pure $ (getValueFromIR freshSet >>= extractValue :: Maybe CollectionSet) == Just HS.empty && (getValueFromIR freshMap >>= extractValue :: Maybe CollectionMap) == Just HM.empty
    it "exposes the module through the evaluator" do
        let expression = List [Symbol "size", List [Symbol "set-from-list", List [Symbol "quote",List [Integer 1,Integer 1,Integer 2]]]]
        result <- runEvalSimple (eval expression) (M.singleton "quote" quote : envFromModule collections <> envFromModule dataModule)
        case result of
            Left err -> expectationFailure $ show err
            Right (value,_) -> value `shouldBe` Integer 2
    prop "partial applications can be reused across collections" $ \(Key key) (Key value) -> ioProperty do
        emptyMap <- emptyCollection "empty-map"
        emptySet <- emptyCollection "empty-set"
        putKey <- call "put" [key]
        putValue <- invoke putKey [value]
        getKey <- call "get" [key]
        hasKey <- call "contains?" [key]
        removeKey <- call "remove" [key]
        addKey <- call "add" [key]
        first <- invoke putValue [emptyMap]
        second <- invoke putValue [first]
        set <- invoke addKey [emptySet]
        got <- invoke getKey [second]
        member <- invoke hasKey [set]
        absent <- invoke hasKey [emptyMap]
        removedMap <- invoke removeKey [first]
        removedSet <- invoke removeKey [set]
        sizes <- traverse (\c -> call "size" [c]) [emptyMap, emptySet, removedMap, removedSet]
        pure $ got == value && member == Bool True && absent == Bool False && sizes == replicate 4 (Integer 0)
    it "partially applies incoming maps and exclusions before the target" do
        incoming <- makeMap [(Integer 1, String "new")]
        target <- makeMap [(Integer 1, String "old"), (Integer 2, String "keep")]
        mergeIncoming <- call "merge" [incoming]
        merged <- invoke mergeIncoming [target]
        call "get" [Integer 1, merged] `shouldReturn` String "new"
        call "get" [Integer 2, merged] `shouldReturn` String "keep"
        exclusions <- makeSet [Integer 1]
        set <- makeSet [Integer 1, Integer 2]
        exclude <- call "difference" [exclusions]
        remaining <- invoke exclude [set]
        call "elements" [remaining] `shouldReturn` List [Integer 2]
    prop "map put/get and removal preserve the original map" $ \(Key k) (Key v) -> ioProperty do
        original <- emptyCollection "empty-map"
        updated <- call "put" [k, v, original]
        removed <- call "remove" [k, updated]
        found <- call "get" [k, updated]
        oldSize <- call "size" [original]
        newSize <- call "size" [removed]
        pure $ found == v && oldSize == Integer 0 && newSize == Integer 0
    prop "map entries round-trip and later duplicate keys win" $ \(Key k) (Key a) (Key b) -> ioProperty do
        m <- makeMap [(k,a),(k,b)]
        entries <- call "entries" [m]
        rebuilt <- call "map-from-list" [entries]
        value <- call "get" [k, rebuilt]
        size <- call "size" [rebuilt]
        pure $ value == b && size == Integer 1
    prop "merge gives the incoming map precedence" $ \(Key k) (Key a) (Key b) -> ioProperty do
        left <- makeMap [(k,a)]
        right <- makeMap [(k,b)]
        merged <- call "merge" [right, left]
        result <- call "get" [k, merged]
        old <- call "get" [k, left]
        pure $ result == b && old == a
    prop "set add is idempotent and preserves the original" $ \(Key k) -> ioProperty do
        original <- emptyCollection "empty-set"
        a <- call "add" [k, original]
        b <- call "add" [k, a]
        removed <- call "remove" [k, b]
        sizes <- traverse (\c -> call "size" [c]) [original,a,b,removed]
        member <- call "contains?" [k, b]
        pure $ sizes == fmap Integer [0,1,1,0] && member == Bool True
    prop "set algebra matches the integer reference model" $ \(xs :: [Int]) (ys :: [Int]) -> ioProperty do
        a <- makeSet $ fmap Integer xs
        b <- makeSet $ fmap Integer ys
        u <- call "union" [a,b]
        i <- call "intersection" [a,b]
        d <- call "difference" [b, a]
        sub <- call "subset?" [a,b]
        let x = HS.fromList $ fmap Integer xs
            y = HS.fromList $ fmap Integer ys
        pure $ (getValueFromIR u >>= extractValue :: Maybe CollectionSet) == Just (HS.union x y) && (getValueFromIR i >>= extractValue :: Maybe CollectionSet) == Just (HS.intersection x y) && (getValueFromIR d >>= extractValue :: Maybe CollectionSet) == Just (HS.difference x y) && sub == Bool (HS.isSubsetOf x y)
    prop "equal reconstructed keys hash equally and retrieve the same entry" $ \(Key k) salt -> ioProperty do
        let copy = rebuild k
        m <- makeMap [(k,Integer 42)]
        found <- call "get" [copy, m]
        pure $ k == copy && hashWithSalt salt k == hashWithSalt salt copy && found == Integer 42
    it "hashes equal dotted symbols and signed zeros identically" do
        let pairs = [(Float 0, Float (-0)), (DottedSymbol "a.b" ["a","b"], DottedSymbol "a.b" [])] :: [(IR Eval,IR Eval)]
        mapM_ (\(a,b) -> do
            a `shouldBe` b
            hashWithSalt 123 a `shouldBe` hashWithSalt 123 b
            s <- makeSet [a,b]
            call "size" [s] `shouldReturn` Integer 1) pairs
    it "wraps actual Haskell collections and retains Void" do
        m <- makeMap [(Void,Void)]
        s <- makeSet [Void]
        (getValueFromIR m >>= extractValue :: Maybe CollectionMap) `shouldBe` Just (HM.singleton Void Void)
        (getValueFromIR s >>= extractValue :: Maybe CollectionSet) `shouldBe` Just (HS.singleton Void)
        call "contains?" [Void, m] `shouldReturn` Bool True
        call "contains?" [Integer 9, m] `shouldReturn` Bool False
        call "get" [Integer 9, m] `shouldReturn` Void
        call "keys" [m] `shouldReturn` List [Void]
        call "values" [m] `shouldReturn` List [Void]
        call "elements" [s] `shouldReturn` List [Void]
        mapM_ (\c -> do
            cleared <- call "clear" [c]
            call "empty?" [cleared] `shouldReturn` Bool True
            call "size" [c] `shouldReturn` Integer 1) [m,s]
    it "accepts all opaque IR constructors using existing non-reflexive equality" do
        let keys = [NativeValue $ hostValue (42 :: Int), NativeFunc pure, Special $ const $ pure Void, Evaluable $ pure Void, Closure [] [Void] [], Float (0/0)]
        mapM_ (\k -> do
            m <- makeMap [(k,Integer 1)]
            s <- makeSet [k]
            call "size" [m] `shouldReturn` Integer 1
            call "size" [s] `shouldReturn` Integer 1
            call "contains?" [k, m] `shouldReturn` Bool False
            call "contains?" [k, s] `shouldReturn` Bool False) keys
    it "rejects malformed entries and wrong collection kinds" do
        s <- makeSet []
        m <- makeMap []
        reject "map-from-list" [List [List [Integer 1]]]
        reject "map-from-list" [List [List [Integer 1,Integer 2,Integer 3]]]
        reject "map-from-list" [Void]
        reject "set-from-list" [Void]
        reject "get" [Void, s]
        reject "add" [Void, m]
        reject "union" [s,m]
        reject "merge" [s, m]
        reject "size" [NativeValue $ hostValue (42 :: Int)]
