% Snapshot.OrdCompare
-module(snapshot_ordCompare@ps).
-export([ 'Key'/0
        , 'Key'/1
        , eqKey/0
        , ordKey/0
        , maxNumber/0
        , maxNumber/2
        , lessThanByCompare/0
        , lessThanByCompare/2
        , compareSums/0
        , compareSums/3
        , compareStrings/0
        , compareNumbers/0
        , compareKeys/0
        , compareInts/0
        , compareChars/0
        , compareBooleans/0
        , 'main.0'/0
        , main/0
        ]).
-compile(no_auto_import).
-define( IS_KNOWN_TAG(Tag, Arity, V)
       , ((erlang:is_tuple(V))
           andalso (((Arity + 1) =:= (erlang:tuple_size(V)))
             andalso (Tag =:= (erlang:element(1, V)))))
       ).

'Key'() ->
  fun 'Key'/1.

'Key'(X) ->
  X.

eqKey() ->
  #{ eq =>
     fun
       (X = #{ n := X@1 }) ->
         fun
           (Y = #{ n := Y@1 }) ->
             (X@1 =:= Y@1)
               andalso ((erlang:map_get(s, X)) =:= (erlang:map_get(s, Y)))
         end
     end
   }.

ordKey() ->
  #{ compare =>
     fun
       (X = #{ n := X@1 }) ->
         fun
           (Y = #{ n := Y@1 }) ->
             begin
               V = data_ord@foreign:ordIntImpl({lT}, {eQ}, {gT}, X@1, Y@1),
               case V of
                 {lT} ->
                   {lT};
                 {gT} ->
                   {gT};
                 _ ->
                   begin
                     #{ s := Y@2 } = Y,
                     #{ s := X@2 } = X,
                     data_ord@foreign:ordStringImpl({lT}, {eQ}, {gT}, X@2, Y@2)
                   end
               end
             end
         end
     end
   , 'Eq0' =>
     fun
       (_) ->
         eqKey()
     end
   }.

maxNumber() ->
  fun
    (X) ->
      fun
        (Y) ->
          maxNumber(X, Y)
      end
  end.

maxNumber(X, Y) ->
  begin
    V = data_ord@foreign:ordNumberImpl({lT}, {eQ}, {gT}, X, Y),
    case V of
      {lT} ->
        Y;
      {eQ} ->
        X;
      {gT} ->
        X;
      _ ->
        erlang:error({fail, <<"Failed pattern match">>})
    end
  end.

lessThanByCompare() ->
  fun
    (A) ->
      fun
        (B) ->
          lessThanByCompare(A, B)
      end
  end.

lessThanByCompare(A, B) ->
  A < B.

compareSums() ->
  fun
    (A) ->
      fun
        (B) ->
          fun
            (C) ->
              compareSums(A, B, C)
          end
      end
  end.

compareSums(A, B, C) ->
  data_ord@foreign:ordIntImpl({lT}, {eQ}, {gT}, A + B, B + C).

compareStrings() ->
  erlang:map_get(compare, data_ord@ps:ordString()).

compareNumbers() ->
  erlang:map_get(compare, data_ord@ps:ordNumber()).

compareKeys() ->
  erlang:map_get(compare, ordKey()).

compareInts() ->
  erlang:map_get(compare, data_ord@ps:ordInt()).

compareChars() ->
  erlang:map_get(compare, data_ord@ps:ordChar()).

compareBooleans() ->
  erlang:map_get(compare, data_ord@ps:ordBoolean()).

'main.0'() ->
  (test_assert@ps:assert())(true).

main() ->
  fun
    () ->
      begin
        V = test_assert@ps:assert(),
        V@1 = ordKey(),
        ('main.0'())(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(begin
           V@2 =
             ((erlang:map_get(compare, V@1))(#{ n => 1, s => <<"z">> }))
             (#{ n => 2, s => <<"a">> }),
           ?IS_KNOWN_TAG(lT, 0, V@2)
         end))(),
        (V(begin
           V@3 =
             ((erlang:map_get(compare, V@1))(#{ n => 2, s => <<"a">> }))
             (#{ n => 2, s => <<"b">> }),
           ?IS_KNOWN_TAG(lT, 0, V@3)
         end))(),
        (V(begin
           V@4 =
             ((erlang:map_get(compare, V@1))(#{ n => 2, s => <<"b">> }))
             (#{ n => 2, s => <<"b">> }),
           ?IS_KNOWN_TAG(eQ, 0, V@4)
         end))(),
        (V(begin
           V@5 =
             ((erlang:map_get(compare, V@1))(#{ n => 3, s => <<"a">> }))
             (#{ n => 2, s => <<"b">> }),
           ?IS_KNOWN_TAG(gT, 0, V@5)
         end))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V(true))(),
        (V((maxNumber(1.0, 2.0)) == 2.0))()
      end
  end.

