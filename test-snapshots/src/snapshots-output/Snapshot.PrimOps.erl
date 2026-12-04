% Snapshot.PrimOps
-module(snapshot_primOps@ps).
-export([ stringOps/0
        , stringOps/2
        , numberOps/0
        , numberOps/2
        , intOps/0
        , intOps/2
        , booleanOps/0
        , booleanOps/2
        ]).
-compile(no_auto_import).
stringOps() ->
  fun
    (X) ->
      fun
        (Y) ->
          stringOps(X, Y)
      end
  end.

stringOps(X, Y) ->
  array:from_list([<<X/binary, Y/binary>>]).

numberOps() ->
  fun
    (X) ->
      fun
        (Y) ->
          numberOps(X, Y)
      end
  end.

numberOps(X, Y) ->
  array:from_list([X + Y, X / Y, X * Y, X - Y]).

intOps() ->
  fun
    (X) ->
      fun
        (Y) ->
          intOps(X, Y)
      end
  end.

intOps(X, Y) ->
  array:from_list([ X band Y
                  , X bor Y
                  , X bsr Y
                  , X bsl Y
                  , X bsr Y
                  , X xor Y
                  , X + Y
                  , case {X, Y} of
                      {Div, Divisor} ->
                        case Divisor of
                          0 ->
                            0;
                          _ when Div < 0 ->
                            ((Div - (erlang:abs(Divisor))) + 1) div Divisor;
                          _ ->
                            Div div Divisor
                        end
                    end
                  , X * Y
                  , X - Y
                  ]).

booleanOps() ->
  fun
    (X) ->
      fun
        (Y) ->
          booleanOps(X, Y)
      end
  end.

booleanOps(X, Y) ->
  array:from_list([X andalso Y, X orelse Y]).

