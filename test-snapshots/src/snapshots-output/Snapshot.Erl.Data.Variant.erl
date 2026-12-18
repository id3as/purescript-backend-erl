% Snapshot.Erl.Data.Variant
-module(snapshot_erl_data_variant@ps).
-export([ showArray/0
        , show2/0
        , test3/0
        , test3/1
        , test2/0
        , test2/1
        , test1/0
        , test1/1
        , noInline/0
        , noInline/1
        , demandAnalysisBug/0
        , demandAnalysisBug/1
        , result/0
        ]).
-compile(no_auto_import).
-define( MEMOIZE_AS(Key, _Metadata, Expr)
       , case persistent_term:get(Key, undefined) of
           undefined ->
             begin
               MemoizeAsResult = Expr,
               persistent_term:put(Key, MemoizeAsResult),
               MemoizeAsResult
             end;
           MemoizeAsResult ->
             MemoizeAsResult
         end
       ).

showArray() ->
  #{ show =>
     (data_show@ps:showArrayImpl())
     (erlang:map_get(show, data_unit@ps:showUnit()))
   }.

show2() ->
  erlang:map_get(
    show,
    erl_data_variant@ps:showVariant(
      undefined,
      #{ variantTags =>
         fun
           (_) ->
             {cons, a, {cons, b, {cons, c, {nil}}}}
         end
       },
      #{ variantShows =>
         fun
           (_) ->
             { cons
             , data_show@ps:showIntImpl()
             , { cons
               , data_show@ps:showStringImpl()
               , {cons, erlang:map_get(show, showArray()), {nil}}
               }
             }
         end
       }
    )
  ).

test3() ->
  fun test3/1.

test3(R) ->
  if
    (erlang:element(1, R)) =:= c ->
      (erlang:map_get(show, showArray()))(erlang:element(2, R));
    (erlang:element(1, R)) =:= b ->
      data_show@foreign:showStringImpl(erlang:element(2, R));
    (erlang:element(1, R)) =:= a ->
      data_show@foreign:showIntImpl(erlang:element(2, R));
    true ->
      erlang:error(<<
        "Data.Variant: pattern match failure [atom(",
        (erlang:atom_to_binary(erlang:element(1, R)))/binary,
        ")]"
      >>)
  end.

test2() ->
  fun test2/1.

test2(_) ->
  fun
    ({a, Value}) ->
      fun
        ({a, Value@1}) ->
          { data_show@foreign:showIntImpl(Value)
          , data_show@foreign:showIntImpl(Value@1)
          };
        ({b, Value@1}) ->
          {data_show@foreign:showIntImpl(Value), Value@1};
        ({c, Value@1}) ->
          { data_show@foreign:showIntImpl(Value)
          , (erlang:map_get(show, showArray()))(Value@1)
          }
      end;
    ({b, Value}) ->
      begin
        V =
          fun
            ({a, Value@1}) ->
              fun
                (B1) ->
                  {B1, data_show@foreign:showIntImpl(Value@1)}
              end;
            ({b, Value@1}) ->
              fun
                (B1) ->
                  {B1, Value@1}
              end;
            ({c, Value@1}) ->
              fun
                (B1) ->
                  {B1, (erlang:map_get(show, showArray()))(Value@1)}
              end
          end,
        fun
          (A) ->
            (V(A))(Value)
        end
      end;
    ({c, Value}) ->
      fun
        (V2) ->
          {(erlang:map_get(show, showArray()))(Value), (show2())(V2)}
      end
  end.

test1() ->
  fun test1/1.

test1(_) ->
  fun
    ({a, Value}) ->
      if
        Value =:= 5 ->
          6;
        true ->
          erlang:error({fail, <<"Failed pattern match">>})
      end;
    ({b, Value}) ->
      if
        Value =:= <<"5">> ->
          7;
        true ->
          erlang:error({fail, <<"Failed pattern match">>})
      end;
    ({c, Value}) ->
      case (array:size(Value)) =:= 5 of
        true ->
          8;
        _ ->
          erlang:error({fail, <<"Failed pattern match">>})
      end
  end.

noInline() ->
  fun noInline/1.

noInline(A) ->
  A.

demandAnalysisBug() ->
  fun demandAnalysisBug/1.

demandAnalysisBug(R) ->
  ((erlang:element(1, R)) =:= a)
    andalso ((erlang:map_get(nested, erlang:element(2, R))) =:= 2).

result() ->
  ?MEMOIZE_AS(
    {snapshot_erl_data_variant@ps, result, '(memoized)'},
    90,
    { { (noInline(test1(undefined)))({a, 5})
      , (noInline(test1(undefined)))({b, <<"5">>})
      , (noInline(test1(undefined)))
        ({c, array:from_list([unit, unit, unit, unit, unit])})
      }
    , ((noInline(test2(undefined)))({a, 1}))({a, 2})
    , { (noInline(fun test3/1))({a, 5})
      , (noInline(fun test3/1))({b, <<"hi">>})
      , (noInline(fun test3/1))({c, array:from_list([unit, unit, unit])})
      }
    , { (noInline(fun demandAnalysisBug/1))({a, #{ nested => 2 }})
      , (noInline(fun demandAnalysisBug/1))({a, #{ nested => 3 }})
      , (noInline(fun demandAnalysisBug/1))({b, unit})
      }
    }
  ).

