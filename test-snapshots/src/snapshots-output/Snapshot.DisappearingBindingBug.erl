% Snapshot.DisappearingBindingBug
-module(snapshot_disappearingBindingBug@ps).
-export([thing/0, thing/1]).
-compile(no_auto_import).
thing() ->
  fun thing/1.

thing(#{ prefix := Opts, secondBit := Opts@1 }) ->
  if
    Opts ->
      [<<"prefix">>];
    true ->
      [<<"prefix">>]
  end
    ++ (if
      Opts@1 ->
        [<<"secondbit">>];
      true ->
        [<<"nosecondbit">>]
    end
      ++ [<<"this">>, <<"goes">>, <<"missing">>]).

