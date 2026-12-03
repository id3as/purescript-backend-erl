% Snapshot.IntDiv
-module(snapshot_intDiv@ps).
-export([ remBy/0
        , remBy/2
        , quotBy/0
        , quotBy/2
        , modBy/0
        , modBy/2
        , divDifferenceBy1000/0
        , divDifferenceBy1000/2
        , divBy1000/0
        , divBy1000/1
        , divBy/0
        , divBy/2
        , 'main.0'/0
        , main/0
        ]).
-compile(no_auto_import).
remBy() ->
  fun
    (X) ->
      fun
        (Y) ->
          remBy(X, Y)
      end
  end.

remBy(X, Y) ->
  X rem Y.

quotBy() ->
  fun
    (X) ->
      fun
        (Y) ->
          quotBy(X, Y)
      end
  end.

quotBy(X, Y) ->
  X div Y.

modBy() ->
  fun
    (X) ->
      fun
        (Y) ->
          modBy(X, Y)
      end
  end.

modBy(X, Y) ->
  data_euclideanRing@foreign:intMod(X, Y).

divDifferenceBy1000() ->
  fun
    (A) ->
      fun
        (B) ->
          divDifferenceBy1000(A, B)
      end
  end.

divDifferenceBy1000(A, B) ->
  case A - B of
    Div when Div >= 0 ->
      Div div 1000;
    Div@1 ->
      (Div@1 - 999) div 1000
  end.

divBy1000() ->
  fun divBy1000/1.

divBy1000(X) ->
  case X of
    Div when Div >= 0 ->
      Div div 1000;
    Div@1 ->
      (Div@1 - 999) div 1000
  end.

divBy() ->
  fun
    (X) ->
      fun
        (Y) ->
          divBy(X, Y)
      end
  end.

divBy(X, Y) ->
  case X of
    Div ->
      case Y of
        0 ->
          0;
        Divisor when Divisor > 0 ->
          case Div >= 0 of
            true ->
              Div div Divisor;
            false ->
              ((Div - Divisor) + 1) div Divisor
          end;
        Divisor@1 ->
          - case Div >= 0 of
            true ->
              Div div (- Divisor@1);
            false ->
              ((Div - (- Divisor@1)) + 1) div (- Divisor@1)
          end
      end
  end.

'main.0'() ->
  (test_assert@foreign:assertImpl(<<"1999 div 1000">>))((divBy1000(1999)) =:= 1).

main() ->
  fun
    () ->
      begin
        ('main.0'())(),
        ((test_assert@foreign:assertImpl(<<"0 div 1000">>))
         ((divBy1000(0)) =:= 0))(),
        ((test_assert@foreign:assertImpl(<<"-1 div 1000">>))
         ((divBy1000(-1)) =:= -1))(),
        ((test_assert@foreign:assertImpl(<<"-1000 div 1000">>))
         ((divBy1000(-1000)) =:= -1))(),
        ((test_assert@foreign:assertImpl(<<"-1001 div 1000">>))
         ((divBy1000(-1001)) =:= -2))(),
        ((test_assert@foreign:assertImpl(<<"(1 - 1025) div 1000">>))
         ((divDifferenceBy1000(1, 1025)) =:= -2))(),
        ((test_assert@foreign:assertImpl(<<"7 div 2">>))((divBy(7, 2)) =:= 3))(),
        ((test_assert@foreign:assertImpl(<<"-7 div 2">>))
         ((divBy(-7, 2)) =:= -4))(),
        ((test_assert@foreign:assertImpl(<<"7 div -2">>))
         ((divBy(7, -2)) =:= -3))(),
        ((test_assert@foreign:assertImpl(<<"-7 div -2">>))
         ((divBy(-7, -2)) =:= 4))(),
        ((test_assert@foreign:assertImpl(<<"7 div 0">>))((divBy(7, 0)) =:= 0))(),
        ((test_assert@foreign:assertImpl(<<"-7 mod 2">>))((modBy(-7, 2)) =:= 1))(),
        ((test_assert@foreign:assertImpl(<<"-7 mod -2">>))
         ((modBy(-7, -2)) =:= 1))(),
        ((test_assert@foreign:assertImpl(<<"div and mod agree">>))
         ((((divBy(-7, 2)) * 2) + (modBy(-7, 2))) =:= -7))(),
        Big = ((2097152 * 2097152) * 2048) + 1,
        ((test_assert@foreign:assertImpl(<<"(2^53 + 1) div 1">>))
         ((divBy(Big, 1)) =:= Big))(),
        ((test_assert@foreign:assertImpl(<<"-(2^53 + 1) div 2">>))
         ((divBy(- Big, 2)) =:= ((- ((2097152 * 2097152) * 1024)) - 1)))(),
        ((test_assert@foreign:assertImpl(<<"-7 quot 2">>))
         ((quotBy(-7, 2)) =:= -3))(),
        ((test_assert@foreign:assertImpl(<<"-7 rem 2">>))
         ((remBy(-7, 2)) =:= -1))()
      end
  end.

