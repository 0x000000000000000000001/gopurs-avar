module Test.Main where

import Prelude
import Data.Either (Either(..))
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.AVar as AVar
import Effect.Aff (attempt, launchAff_)
import Effect.Aff.AVar as AffAVar
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Exception (error, message)
import Effect.Ref as Ref
import Test.Assert (assert')

test :: String -> Effect Boolean -> Effect Unit
test s k = k >>= \r -> assert' s r *> log ("[OK] " <> s)

test_tryRead_full :: Effect Unit
test_tryRead_full = test "tryRead/full" do
  var <- AVar.new "foo"
  val1 <- AVar.tryRead var
  val2 <- AVar.tryRead var
  pure (val1 == Just "foo" && val2 == Just "foo")

test_tryRead_empty :: Effect Unit
test_tryRead_empty = test "tryRead/empty" do
  var <- AVar.empty
  val1 :: Maybe Unit <- AVar.tryRead var
  pure (val1 == Nothing)

test_tryPut_full :: Effect Unit
test_tryPut_full = test "tryPut/full" do
  var <- AVar.new "foo"
  res <- AVar.tryPut "bar" var
  pure (not res)

test_tryPut_empty :: Effect Unit
test_tryPut_empty = test "tryPut/empty" do
  var <- AVar.empty
  res <- AVar.tryPut "foo" var
  val <- AVar.tryRead var
  pure (res && val == Just "foo")

test_tryTake_full :: Effect Unit
test_tryTake_full = test "tryTake/full" do
  var <- AVar.new "foo"
  res1 <- AVar.tryTake var
  res2 <- AVar.tryTake var
  pure (res1 == Just "foo" && res2 == Nothing)

test_tryTake_empty :: Effect Unit
test_tryTake_empty = test "tryTake/empty" do
  var <- AVar.empty
  res1 <- AVar.tryTake var
  res2 <- AVar.tryPut "foo" var
  res3 <- AVar.tryTake var
  pure (res1 == Nothing && res2 && res3 == Just "foo")

test_put_take :: Effect Unit
test_put_take = test "put/take" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  _ <- AVar.take var $ traverse_ \val ->
    void $ Ref.modify (_ <> val) ref
  eq "barfoo" <$> Ref.read ref

test_put_read_take :: Effect Unit
test_put_read_take = test "put/read/take" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  _ <- AVar.read var $ traverse_ \val ->
    void $ Ref.modify (_ <> val <> "baz") ref
  _ <- AVar.take var $ traverse_ \val ->
    void $ Ref.modify (_ <> val) ref
  eq "barfoobazfoo" <$> Ref.read ref

test_take_put :: Effect Unit
test_take_put = test "take/put" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.take var $ traverse_ \val ->
    void $ Ref.modify (_ <> val) ref
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  eq "foobar" <$> Ref.read ref

test_take_read_put :: Effect Unit
test_take_read_put = test "take/read/put" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.take var $ traverse_ \val ->
    void $ Ref.modify (_ <> val) ref
  _ <- AVar.read var $ traverse_ \val ->
    void $ Ref.modify (_ <> val <> "baz") ref
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  eq "foobazfoobar" <$> Ref.read ref

test_read_put_take :: Effect Unit
test_read_put_take = test "read/put/take" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.read var $ traverse_ \val ->
    void $ Ref.modify (_ <> val <> "baz") ref
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  _ <- AVar.take var $ traverse_ \val -> do
    void $ Ref.modify (_ <> val) ref
  eq "foobazbarfoo" <$> Ref.read ref

test_read_take_put :: Effect Unit
test_read_take_put = test "read/take/put" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.read var $ traverse_ \val -> do
    void $ Ref.modify (_ <> val <> "baz") ref
    void $ AVar.take var $ traverse_ \val' ->
      void $ Ref.modify (_ <> val') ref
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  eq "foobazbarfoo" <$> Ref.read ref

test_kill_full :: Effect Unit
test_kill_full = test "kill/full" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.put "foo" var $ traverse_ \_ ->
    void $ Ref.modify (_ <> "bar") ref
  AVar.kill (error "Die.") var
  _ <- AVar.read var case _ of
    Left err -> void $ Ref.modify (_ <> message err) ref
    Right _ -> void $ Ref.modify (_ <> "BAD") ref
  eq "barDie." <$> Ref.read ref

test_kill_empty :: Effect Unit
test_kill_empty = test "kill/empty" do
  ref <- Ref.new ""
  var <- AVar.empty
  AVar.kill (error "Die.") var
  _ <- AVar.read var case _ of
    Left err -> void $ Ref.modify (_ <> message err) ref
    Right _ -> void $ Ref.modify (_ <> "BAD") ref
  eq "Die." <$> Ref.read ref

test_kill_pending :: Effect Unit
test_kill_pending = test "kill/pending" do
  ref <- Ref.new ""
  var <- AVar.empty
  let
    cb s = case _ of
      Left err -> void $ Ref.modify (_ <> s <> message err) ref
      Right _ -> void $ Ref.modify (_ <> "BAD") ref
  _ <- AVar.take var (cb "a")
  _ <- AVar.take var (cb "b")
  _ <- AVar.read var (cb "c")
  _ <- AVar.read var (cb "d")
  AVar.kill (error "-die.") var
  eq "c-die.d-die.a-die.b-die." <$> Ref.read ref

test_cancel :: Effect Unit
test_cancel = test "cancel" do
  ref <- Ref.new ""
  v1 <- AVar.new ""
  c1 <- AVar.put "a" v1 $ traverse_ \_ -> void $ Ref.modify (_ <> "a") ref
  c2 <- AVar.put "b" v1 $ traverse_ \_ -> void $ Ref.modify (_ <> "b") ref
  _ <- AVar.put "c" v1 $ traverse_ \_ -> void $ Ref.modify (_ <> "c") ref
  c1
  c2
  _ <- AVar.tryTake v1
  _ <- AVar.tryTake v1
  _ <- AVar.tryTake v1
  v2 <- AVar.empty
  _ <- AVar.take v2 $ traverse_ \_ -> void $ Ref.modify (_ <> "d") ref
  c5 <- AVar.take v2 $ traverse_ \_ -> void $ Ref.modify (_ <> "e") ref
  _ <- AVar.take v2 $ traverse_ \_ -> void $ Ref.modify (_ <> "f") ref
  c5
  _ <- AVar.tryPut "a" v2
  _ <- AVar.tryPut "b" v2
  _ <- AVar.tryPut "c" v2
  v3 <- AVar.empty
  _ <- AVar.read v3 $ traverse_ \_ -> void $ Ref.modify (_ <> "g") ref
  c8 <- AVar.read v3 $ traverse_ \_ -> void $ Ref.modify (_ <> "h") ref
  c9 <- AVar.read v3 $ traverse_ \_ -> void $ Ref.modify (_ <> "i") ref
  c8
  c9
  _ <- AVar.tryPut "a" v3
  eq "cdfg" <$> Ref.read ref

test_status :: Effect Unit
test_status = test "status/predicates" do
  var <- AVar.empty
  s0 <- AVar.status var
  ok0 <- pure (AVar.isEmpty s0 && not (AVar.isFilled s0) && not (AVar.isKilled s0))
  _ <- AVar.tryPut 42 var
  s1 <- AVar.status var
  let
    ok1 = case s1 of
      AVar.Filled 42 -> AVar.isFilled s1 && not (AVar.isEmpty s1) && not (AVar.isKilled s1)
      _ -> false
  _ <- AVar.tryTake var
  s2 <- AVar.status var
  let ok2 = AVar.isEmpty s2
  AVar.kill (error "boom") var
  s3 <- AVar.status var
  let
    ok3 = case s3 of
      AVar.Killed err -> message err == "boom" && AVar.isKilled s3 && not (AVar.isEmpty s3) && not (AVar.isFilled s3)
      _ -> false
  pure (ok0 && ok1 && ok2 && ok3)

test_kill_operations :: Effect Unit
test_kill_operations = test "kill/operations-and-idempotence" do
  ref <- Ref.new ""
  var <- AVar.new "init"
  AVar.kill (error "first") var
  AVar.kill (error "second") var
  tp <- AVar.tryPut "nope" var
  tt <- AVar.tryTake var
  tr <- AVar.tryRead var
  _ <- AVar.put "later" var case _ of
    Left err -> void $ Ref.modify (_ <> "p:" <> message err <> ";") ref
    Right _ -> void $ Ref.modify (_ <> "BAD") ref
  _ <- AVar.take var case _ of
    Left err -> void $ Ref.modify (_ <> "t:" <> message err <> ";") ref
    Right _ -> void $ Ref.modify (_ <> "BAD") ref
  out <- Ref.read ref
  pure (not tp && tt == Nothing && tr == Nothing && out == "p:first;t:first;")

test_kill_mid_drain :: Effect Unit
test_kill_mid_drain = test "kill/mid-drain" do
  ref <- Ref.new ""
  var <- AVar.empty
  _ <- AVar.read var case _ of
    Left _ -> void $ Ref.modify (_ <> "BAD_R") ref
    Right val -> do
      void $ Ref.modify (_ <> "r:" <> val <> ";") ref
      void $ AVar.take var case _ of
        Left err -> void $ Ref.modify (_ <> "t2:" <> message err <> ";") ref
        Right _ -> void $ Ref.modify (_ <> "BAD_T2") ref
      AVar.kill (error "mid") var
  _ <- AVar.put "v" var case _ of
    Left _ -> void $ Ref.modify (_ <> "BAD_P") ref
    Right _ -> void $ Ref.modify (_ <> "p:ok;") ref
  out <- Ref.read ref
  pure (out == "r:v;p:ok;t2:mid;")

test_fifo_ordering :: Effect Unit
test_fifo_ordering = test "fifo/puts-takes-reads" do
  ref <- Ref.new ""
  v1 <- AVar.new "0"
  _ <- AVar.put "1" v1 $ traverse_ \_ -> void $ Ref.modify (_ <> "p1") ref
  _ <- AVar.put "2" v1 $ traverse_ \_ -> void $ Ref.modify (_ <> "p2") ref
  a <- AVar.tryTake v1
  b <- AVar.tryTake v1
  c <- AVar.tryTake v1
  d <- AVar.tryTake v1
  pOrder <- Ref.read ref
  ref2 <- Ref.new ""
  v2 <- AVar.empty
  _ <- AVar.take v2 $ traverse_ \x -> void $ Ref.modify (_ <> "t1:" <> x <> ";") ref2
  _ <- AVar.take v2 $ traverse_ \x -> void $ Ref.modify (_ <> "t2:" <> x <> ";") ref2
  _ <- AVar.tryPut "x" v2
  _ <- AVar.tryPut "y" v2
  tOrder <- Ref.read ref2
  pure
    ( a == Just "0"
        && b == Just "1"
        && c == Just "2"
        && d == Nothing
        && pOrder == "p1p2"
        && tOrder == "t1:x;t2:y;"
    )

test_polymorphic_types :: Effect Unit
test_polymorphic_types = test "polymorphic/int-and-record" do
  intRef <- Ref.new 0
  intVar <- AVar.empty
  _ <- AVar.put 7 intVar $ traverse_ \_ -> void $ Ref.modify (_ + 1) intRef
  _ <- AVar.read intVar $ traverse_ \n -> void $ Ref.modify (_ + n) intRef
  _ <- AVar.take intVar $ traverse_ \n -> void $ Ref.modify (_ + n * 10) intRef
  intTotal <- Ref.read intRef
  recRef <- Ref.new false
  recVar <- AVar.new { x: 3, y: true }
  _ <- AVar.take recVar $ traverse_ \r -> Ref.write (r.x == 3 && r.y) recRef
  AVar.kill (error "rec-dead") recVar
  killedRec <- Ref.new ""
  _ <- AVar.take recVar case _ of
    Left err -> Ref.write (message err) killedRec
    Right _ -> Ref.write "BAD" killedRec
  recOk <- Ref.read recRef
  killedMsg <- Ref.read killedRec
  pure (intTotal == 78 && recOk && killedMsg == "rec-dead")

test_aff_avar :: Effect Unit
test_aff_avar = launchAff_ do
  v <- AffAVar.empty
  s0 <- AffAVar.status v
  liftEffect $ assert' "aff/empty" (AVar.isEmpty s0)
  okPut <- AffAVar.tryPut 10 v
  liftEffect $ assert' "aff/tryPut" okPut
  r1 <- AffAVar.read v
  r2 <- AffAVar.tryRead v
  t1 <- AffAVar.take v
  t2 <- AffAVar.tryTake v
  liftEffect $ assert' "aff/read-take" (r1 == 10 && r2 == Just 10 && t1 == 10 && t2 == Nothing)
  AffAVar.put 99 v
  v2 <- AffAVar.new 5
  n2 <- AffAVar.take v2
  liftEffect $ assert' "aff/new-put" (n2 == 5)
  AffAVar.kill (error "aff-kill") v
  res <- attempt (AffAVar.read v)
  let
    killedOk = case res of
      Left err -> message err == "aff-kill"
      Right _ -> false
  liftEffect do
    assert' "aff/kill" killedOk
    log "[OK] aff/avar"

main :: Effect Unit
main = do
  test_tryRead_full
  test_tryRead_empty
  test_tryPut_full
  test_tryPut_empty
  test_tryTake_full
  test_tryTake_empty
  test_put_take
  test_put_read_take
  test_take_put
  test_take_read_put
  test_read_put_take
  test_read_take_put
  test_kill_full
  test_kill_empty
  test_kill_pending
  test_cancel
  test_status
  test_kill_operations
  test_kill_mid_drain
  test_fifo_ordering
  test_polymorphic_types
  test_aff_avar
