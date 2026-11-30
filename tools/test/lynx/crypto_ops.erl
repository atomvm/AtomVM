% Copyright 2026 Peter Madsen-Mygdal <petermm@gmail.com>
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later

-module(crypto_ops).

-export([observe/5]).

slice_leaves(B, Offset) when is_bitstring(B) ->
    Size = bit_size(B),
    Padding = (8 - (Offset + Size) rem 8) rem 8,
    Parent = <<201:640, 5:Offset, B/bitstring, 0:Padding, 77>>,
    Start = 640 + Offset,
    <<_:Start, Slice:Size/bitstring, _/bitstring>> = Parent,
    Slice;
slice_leaves([H | T], Offset) ->
    [slice_leaves(H, Offset) | slice_leaves(T, Offset)];
slice_leaves(T, Offset) when is_tuple(T) ->
    list_to_tuple(slice_leaves(tuple_to_list(T), Offset));
slice_leaves(Other, _Offset) ->
    Other.

part_leaves(B) when is_binary(B) ->
    Parent = <<77:512, B/binary, 88:512>>,
    binary:part(Parent, 64, byte_size(B));
part_leaves([H | T]) ->
    [part_leaves(H) | part_leaves(T)];
part_leaves(T) when is_tuple(T) ->
    list_to_tuple(part_leaves(tuple_to_list(T)));
part_leaves(Other) ->
    Other.

normalize_reason({Tag, {File, Line}, Msg}) when
    is_atom(Tag), is_list(File), is_integer(Line), is_list(Msg)
->
    Tag;
normalize_reason({Tag, Msg}) when is_atom(Tag), is_list(Msg) ->
    Tag;
normalize_reason(Reason) ->
    Reason.

stream_cipher_chunks(State, [], Acc) ->
    Final = crypto:crypto_final(State),
    {lists:reverse(Acc), Final};
stream_cipher_chunks(State, [Chunk | Rest], Acc) ->
    Out = crypto:crypto_update(State, Chunk),
    stream_cipher_chunks(State, Rest, [Out | Acc]).

observe(Op, Mode, Offset, Input0, Extra0) ->
    {CopiedIn, Extra1} = binary_to_term(term_to_binary({Input0, Extra0})),
    {Input, Extra} =
        case Mode of
            copy ->
                {CopiedIn, Extra1};
            bit_slice ->
                slice_leaves({CopiedIn, Extra1}, Offset);
            part_slice ->
                part_leaves({CopiedIn, Extra1})
        end,
    Captured = {captured, Input, Offset, Extra, <<5:3>>},
    true = erlang:garbage_collect(),
    Outcome =
        try
            Res =
                case Op of
                    md5_1 ->
                        erlang:md5(Input);
                    hash_2 ->
                        crypto:hash(Extra, Input);
                    pbkdf2_hmac_5 ->
                        {Digest, Salt, Iter, KeyLen} = Extra,
                        crypto:pbkdf2_hmac(Digest, Input, Salt, Iter, KeyLen);
                    hash_equals_2 ->
                        crypto:hash_equals(Input, Extra);
                    crypto_one_time_4 ->
                        {Cipher, Key, Opts} = Extra,
                        crypto:crypto_one_time(Cipher, Key, Input, Opts);
                    crypto_one_time_5 ->
                        {Cipher, Key, IV, Opts} = Extra,
                        crypto:crypto_one_time(Cipher, Key, IV, Input, Opts);
                    hash_stream ->
                        S0 = crypto:hash_init(Extra),
                        S1 = lists:foldl(fun(Chunk, Acc) -> crypto:hash_update(Acc, Chunk) end, S0, Input),
                        crypto:hash_final(S1);
                    hash_stream_branch ->
                        {Prefix, BranchA, BranchB} = Input,
                        S0 = crypto:hash_init(Extra),
                        S1 = crypto:hash_update(S0, Prefix),
                        SA = crypto:hash_update(S1, BranchA),
                        SB = crypto:hash_update(S1, BranchB),
                        {crypto:hash_final(S1), crypto:hash_final(SA), crypto:hash_final(SB), crypto:hash_final(SA)};
                    hash_stream_err ->
                        case Extra of
                            init ->
                                crypto:hash_init(Input);
                            update_state ->
                                crypto:hash_update(Input, <<"a">>);
                            update_data ->
                                S = crypto:hash_init(sha256),
                                crypto:hash_update(S, Input);
                            final_state ->
                                crypto:hash_final(Input)
                        end;
                    mac_4 ->
                        {Type, SubType, Key} = Extra,
                        crypto:mac(Type, SubType, Key, Input);
                    mac_stream ->
                        {Type, SubType, Key, OutLen} = Extra,
                        S0 = crypto:mac_init(Type, SubType, Key),
                        S1 = lists:foldl(fun(Chunk, Acc) -> crypto:mac_update(Acc, Chunk) end, S0, Input),
                        case OutLen of
                            full -> crypto:mac_final(S1);
                            Len -> crypto:mac_finalN(S1, Len)
                        end;
                    mac_stream_err ->
                        case Extra of
                            {init, Type, SubType} ->
                                crypto:mac_init(Type, SubType, Input);
                            update_state ->
                                crypto:mac_update(Input, <<"a">>);
                            update_data ->
                                S = crypto:mac_init(hmac, sha256, <<"k">>),
                                crypto:mac_update(S, Input);
                            final_state ->
                                crypto:mac_final(Input);
                            {finalN_len, SubType, Key} ->
                                S = crypto:mac_update(crypto:mac_init(hmac, SubType, Key), <<"d">>),
                                crypto:mac_finalN(S, Input);
                            {finalN_cmac_len, Key} ->
                                S = crypto:mac_update(crypto:mac_init(cmac, aes_128_cbc, Key), <<"d">>),
                                crypto:mac_finalN(S, Input);
                            finalN_state ->
                                crypto:mac_finalN(Input, 4)
                        end;
                    aead_6 ->
                        {Cipher, Key, IV, AAD, Flag} = Extra,
                        crypto:crypto_one_time_aead(Cipher, Key, IV, Input, AAD, Flag);
                    aead_7 ->
                        {Cipher, Key, IV, AAD, TagOrLen, Flag} = Extra,
                        crypto:crypto_one_time_aead(Cipher, Key, IV, Input, AAD, TagOrLen, Flag);
                    cipher_stream_3 ->
                        {Cipher, Key, Opts} = Extra,
                        S = crypto:crypto_init(Cipher, Key, Opts),
                        stream_cipher_chunks(S, Input, []);
                    cipher_stream_4 ->
                        {Cipher, Key, IV, Opts} = Extra,
                        S = crypto:crypto_init(Cipher, Key, IV, Opts),
                        stream_cipher_chunks(S, Input, []);
                    cipher_stream_err ->
                        case Extra of
                            update_state ->
                                crypto:crypto_update(Input, <<"a">>);
                            update_data ->
                                S = crypto:crypto_init(aes_128_ctr, <<0:128>>, <<1:128>>, true),
                                crypto:crypto_update(S, Input);
                            final_state ->
                                crypto:crypto_final(Input)
                        end
                end,
            {ok, Res}
        catch
            Class:Reason -> {exception, Class, normalize_reason(Reason)}
        end,
    true = erlang:garbage_collect(),
    {Outcome, Input, Offset, Extra, Captured}.
