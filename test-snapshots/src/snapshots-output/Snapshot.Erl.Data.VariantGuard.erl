% Snapshot.Erl.Data.VariantGuard
-module(snapshot_erl_data_variantGuard@ps).
-export([ 'Id3'/0
        , 'Klv'/0
        , 'MetadataMetadata'/0
        , 'MetadataMetadata'/1
        , 'Metadata'/0
        , 'Metadata'/1
        , noInline/0
        , noInline/1
        , isId3/0
        , isId3/1
        , result/0
        ]).
-compile(no_auto_import).
-define( IS_KNOWN_TAG(Tag, Arity, V)
       , ((erlang:is_tuple(V))
           andalso (((Arity + 1) =:= (erlang:tuple_size(V)))
             andalso (Tag =:= (erlang:element(1, V)))))
       ).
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

'Id3'() ->
  {id3}.

'Klv'() ->
  {klv}.

'MetadataMetadata'() ->
  fun 'MetadataMetadata'/1.

'MetadataMetadata'(X) ->
  X.

'Metadata'() ->
  fun 'Metadata'/1.

'Metadata'(X) ->
  X.

noInline() ->
  fun noInline/1.

noInline(A) ->
  A.

isId3() ->
  fun isId3/1.

isId3(M) ->
  case ?IS_KNOWN_TAG(just, 1, M)
      andalso (((erlang:element(
                   1,
                   erlang:map_get(representation, erlang:element(2, M))
                 ))
        =:= metadata)
        andalso begin
          V =
            erlang:map_get(
              format,
              erlang:element(
                2,
                erlang:map_get(representation, erlang:element(2, M))
              )
            ),
          ?IS_KNOWN_TAG(id3, 0, V)
        end) of
    true ->
      1;
    _ ->
      0
  end.

result() ->
  ?MEMOIZE_AS(
    {snapshot_erl_data_variantGuard@ps, result, '(memoized)'},
    25,
    { (noInline(fun isId3/1))
      ({just, #{ representation => {metadata, #{ format => {id3} }} }})
    , (noInline(fun isId3/1))
      ({just, #{ representation => {metadata, #{ format => {klv} }} }})
    , (noInline(fun isId3/1))({just, #{ representation => {scte35, 5} }})
    , (noInline(fun isId3/1))({nothing})
    }
  ).

