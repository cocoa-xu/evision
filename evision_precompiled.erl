-module(evision_precompiled).
-export([is_precompiled_binary_available/0, install_precompiled_binary_if_available/0]).
-import(checksum, [checksum/0]).

-define(PRECOMPILED_TARBALL_NAME, "evision-nif_~s-~s~s-~s").
-define(PRECOMPILED_DOWNLOAD_URL, "https://github.com/cocoa-xu/evision/releases/download/v~s/~s").
-define(EVISION_SO_FILE, "priv/evision.so").
-define(EVISION_DLL_FILE, "priv/evision.dll").
-define(ERLANG_GENERATED_SOURCE_DIR, "src/generated").
-define(PRECOMPILED_LOCK_STALE_SECONDS, 3600).
-define(PQC_GROUPS, [x25519mlkem768, secp256r1mlkem768, secp384r1mlkem1024, mlkem512, mlkem768, mlkem1024]).
-define(REDIRECT_STATUSES, [301, 302, 303, 307, 308]).
-define(MAX_REDIRECTS, 4).

-include_lib("kernel/include/file.hrl").

app_version() ->
    {ok, Cwd} = file:get_cwd(),
    Src = filename:join([Cwd, "src", "evision.app.src"]),
    case file:read_file(Src) of
        {ok, BinContent} ->
            Content = binary_to_list(BinContent),
            case erl_scan:string(Content) of
                {ok, Tokens, _} ->
                    case erl_parse:parse_term(Tokens) of
                        {ok, {application, evision, App}} ->
                            case proplists:get_value(vsn, App) of
                                undefined ->
                                    "unknown";
                                Version ->
                                    case is_list(Version) of
                                        true ->
                                            Version;
                                        false ->
                                            "unknown"
                                    end
                            end;
                        {error, _} -> 
                            "unknown"
                    end;
                {error, _} ->
                    "unknown"
            end;
        {error, _} ->
            "unknown"
    end.

is_dev() ->
    AppVersion = app_version(),
    case string:find(AppVersion, "-dev") of
        nomatch ->
            {false, AppVersion};
        _ ->
            {true, AppVersion}
    end.

only_darwin(DarwinABI) ->
    case string:prefix(DarwinABI, "darwin") of
        nomatch ->
            DarwinABI;
        _ ->
            "darwin"
    end.

maybe_override_by_env(EnvName, Default) ->
    case os:getenv(EnvName) of
        false ->
            Default;
        Value ->
            Value
    end.

get_target() ->
    TargetParts = string:split(erlang:system_info(system_architecture), "-", all),
    [G_ARCH, G_OS, G_ABI] = case length(TargetParts) of
        4 ->
            [T_ARCH, _, T_OS, T_ABI] = TargetParts,
            [T_ARCH, T_OS, only_darwin(T_ABI)];
        3 ->
            [T_ARCH, T_OS, T_ABI] = TargetParts,
            [T_ARCH, T_OS, only_darwin(T_ABI)];
        1 ->
            case TargetParts of
                ["win32"] ->
                    WIN_ARCH = case maybe_override_by_env("PROCESSOR_ARCHITECTURE", "x86_64") of
                        "ARM64" ->
                            "aarch64";
                        PROCESSOR_ARCHITECTURE ->
                            PROCESSOR_ARCHITECTURE
                    end,
                    [WIN_ARCH, "windows", "msvc"];
                _ ->
                    ["unknown", "unknown", "unknown"]
            end
    end,
    ARCH = maybe_override_by_env("TARGET_ARCH", G_ARCH),
    OS = maybe_override_by_env("TARGET_OS", G_OS),
    ABI = maybe_override_by_env("TARGET_ABI", G_ABI),
    TRIPLET = io_lib:fwrite("~s-~s-~s", [ARCH, OS, ABI]),
    TRIPLET.

%% Precompiled binaries are built for NIF version 2.16, which later versions load too
get_nif_version() ->
    "2.16".

contrib_suffix() ->
    case os:getenv("EVISION_ENABLE_CONTRIB", "true") of
        "true" -> "-contrib";
        _ -> ""
    end.

get_expected_checksum(TarballFilename) ->
    Map = checksum:checksum(),
    case maps:is_key(TarballFilename, Map) of
        true ->
            AlgoAndChecksum = maps:get(TarballFilename, Map),
            case string:split(AlgoAndChecksum, ":") of
                [Algo, Checksum] ->
                    {Algo, Checksum};
                _ ->
                    false
            end;
        false ->
            false
    end.

is_precompiled_binary_available() ->
    case is_dev() of
        {true, _} ->
            false;
        {false, AppVersion} ->
            Target = get_target(),
            NifVersion = get_nif_version(),
            Name = lists:flatten(io_lib:fwrite(?PRECOMPILED_TARBALL_NAME, [NifVersion, Target, contrib_suffix(), AppVersion])),
            TarballFilename = lists:flatten(io_lib:fwrite("~s.tar.gz", [Name])),
            case get_expected_checksum(TarballFilename) of
                false ->
                    {error, lists:flatten(io_lib:fwrite("Cannot find checksum for ~s~n", [Name]))};
                {Algo, Checksum} ->
                    TarballURL = lists:flatten(io_lib:fwrite(?PRECOMPILED_DOWNLOAD_URL, [AppVersion, TarballFilename])),
                    {true, Name, TarballFilename, TarballURL, Algo, Checksum}
            end
    end.

cache_opts() ->
    case os:getenv("MIX_XDG") of
        false ->
            #{};
        _ ->
            #{os => linux}
    end.

%% code from https://erlangforums.com/t/base-16-in-erlang/1468/3
base16_loop(Bin) when is_binary(Bin) ->
    base16_loop(Bin, <<>>).

base16_loop(<<N:8/unit:4,Rest/bitstring>>, Acc) ->
    Hex = integer_to_binary(N, 16),
    PadLen = 8 - byte_size(Hex),
    base16_loop(Rest, <<Acc/binary,
                        <<"00000000">>:PadLen/binary,
                        (integer_to_binary(N, 16))/binary>>);
base16_loop(<<N:1/unit:4,Rest/bitstring>>, Acc) ->
    base16_loop(Rest, <<Acc/binary, (integer_to_binary(N, 16))/binary>>);
base16_loop(<<>>, Acc) ->
    Acc.

compute_checksum(ChecksumAlgo, Filepath) ->
    case file:read_file(Filepath) of
        {ok, BinContent} ->
            Hash = crypto:hash(list_to_atom(ChecksumAlgo), BinContent),
            Checksum = string:to_lower(binary_to_list(base16_loop(Hash))),
            {Filepath, ChecksumAlgo, Checksum};
        _ ->
            {Filepath, nil, nil}
    end.

verify_cached_file(GetChecksumIfExists, ChecksumAlgo, CacheTo) ->
    case GetChecksumIfExists and filelib:is_regular(CacheTo) of
        true ->
            compute_checksum(ChecksumAlgo, CacheTo);
        false ->
            {CacheTo, nil, nil}
    end.

get_cached_path(Filename) ->
    CacheBaseDir = filename:basedir(user_cache, "", cache_opts()),
    CacheDir = maybe_override_by_env("ELIXIR_MAKE_CACHE_DIR", CacheBaseDir),
    file:make_dir(CacheDir),
    {CacheDir, filename:join([CacheDir, Filename])}.

cache_path(Filename, ChecksumAlgo, GetChecksumIfExists) ->
    {CacheDir, FullPath} = get_cached_path(Filename),
    case filelib:is_dir(CacheDir) of
        true ->
            verify_cached_file(GetChecksumIfExists, ChecksumAlgo, FullPath);
        false ->
            {FullPath, nil, nil}
    end.

precompiled_lock_dir(CacheDir) ->
    filename:join([CacheDir, "evision-precompiled.lock"]).

stale_precompiled_lock(LockDir) ->
    case file:read_file_info(LockDir) of
        {ok, #file_info{mtime = MTime}} ->
            Now = calendar:datetime_to_gregorian_seconds(calendar:local_time()),
            Modified = calendar:datetime_to_gregorian_seconds(MTime),
            Now - Modified > ?PRECOMPILED_LOCK_STALE_SECONDS;
        _ ->
            false
    end.

with_precompiled_lock(LockDir, Fun) ->
    case file:make_dir(LockDir) of
        ok ->
            try Fun()
            after file:del_dir_r(LockDir)
            end;
        {error, eexist} ->
            case stale_precompiled_lock(LockDir) of
                true ->
                    file:del_dir_r(LockDir);
                false ->
                    timer:sleep(1000)
            end,
            with_precompiled_lock(LockDir, Fun);
        {error, Reason} ->
            io:fwrite("[ERROR] Failed to acquire precompiled install lock ~s: ~p~n", [LockDir, Reason]),
            exit(failed)
    end.

download_precompiled_binary(URL, CacheTo, ChecksumAlgo) ->
    case do_download(URL) of
        {ok, Body} ->
            file:write_file(CacheTo, Body),
            {FullPath, _, Checksum} = verify_cached_file(true, ChecksumAlgo, CacheTo),
            io:fwrite("[INFO] Precompiled binary tarball downloaded and saved to ~s, ~s=~s~n", [FullPath, ChecksumAlgo, Checksum]),
            {FullPath, ChecksumAlgo, Checksum};
        {error, DownloadError} ->
            io:fwrite("[ERROR] ~ts~n", [DownloadError]),
            {CacheTo, nil, nil}
    end.

download(URL, CacheFilename, ChecksumAlgo, ExpectedChecksum, Overwrite) ->
    {CacheTo, Algo, CachedFileChecksum} = cache_path(CacheFilename, ChecksumAlgo, not Overwrite),
    case CachedFileChecksum of
        nil ->
            io:fwrite("[INFO] not downloaded, will download!~n"),
            download_precompiled_binary(URL, CacheTo, ChecksumAlgo);
        _ -> 
            case ExpectedChecksum == CachedFileChecksum of
                true ->
                    io:fwrite("[INFO] Precompiled binary tarball cached at ~s, checksum[~p]=~p\r\n", [CacheTo, Algo, CachedFileChecksum]),
                    {CacheTo, Algo, CachedFileChecksum};
                false ->
                    io:fwrite("[ERROR] Checksum mismatched ~s[~s=~s], expected:[~p=~p]\r\n", [CacheTo, Algo, CachedFileChecksum, Algo, ExpectedChecksum]),
                    io:fwrite("[WARNING] Will delete cached tarball ~s and re-download", [CacheTo]),
                    file:delete(CacheTo),
                    download_precompiled_binary(URL, CacheTo, ChecksumAlgo)
            end
    end.

certificate_store() ->
    PossibleLocations = [
        %% Configured cacertfile
        os:getenv("ELIXIR_MAKE_CACERT"),

        %% Debian/Ubuntu/Gentoo etc.
        "/etc/ssl/certs/ca-certificates.crt",

        %% Fedora/RHEL 6
        "/etc/pki/tls/certs/ca-bundle.crt",

        %5 OpenSUSE
        "/etc/ssl/ca-bundle.pem",

        %% OpenELEC
        "/etc/pki/tls/cacert.pem",

        %% CentOS/RHEL 7
        "/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem",

        %% Open SSL on MacOS
        "/usr/local/etc/openssl/cert.pem",

        %% MacOS & Alpine Linux
        "/etc/ssl/cert.pem"
    ],
    CheckExistance = lists:map(fun (F) -> 
        {filelib:is_file(F), F}
    end, PossibleLocations),
    ExistingOnes = lists:dropwhile(fun ({X, _}) -> X == false end, CheckExistance),
    case length(ExistingOnes) of
        Len when Len > 0 ->
            {_, Cert} = hd(ExistingOnes),
            Cert;
        _ ->
            io:fwrite("[WARNING] Cannot find CA certificate store in default locations: ~p~n", [PossibleLocations]),
            io:fwrite("You can set environment variable ELIXIR_MAKE_CACERT to the SSL cert on your system.~n"),
            nil
    end.

secure_ssl() ->
    case os:getenv("ELIXIR_MAKE_UNSAFE_HTTPS") of
        nil -> true;
        "FALSE" -> false;
        "false" -> false;
        "nil" -> false;
        "NIL" -> false;
        _ -> true
    end.

%% https://erlef.github.io/security-wg/secure_coding_and_deployment_hardening/inets
ssl_options() ->
    case {secure_ssl(), certificate_store()} of
        {true, CACertFile} when is_list(CACertFile) ->
            [
                {verify, verify_peer},
                {cacertfile, CACertFile},
                {customize_hostname_check, [
                    {match_fun, public_key:pkix_verify_hostname_match_fun(https)}
                ]}
            ];
        _ ->
            [{verify, verify_none}]
    end.

do_download(URL) ->
    application:ensure_started(inets),
    ssl:start(),
    {Mode, Groups} = pqc_config(),
    case pqc_ssl_options(Mode, Groups, ssl_capabilities()) of
        {ok, PQCOptions} -> fetch(URL, Mode, ssl_options() ++ PQCOptions);
        {error, _} = Error -> Error
    end.

pqc_config() ->
    {pqc_mode(os:getenv("EVISION_PQC", "")), pqc_groups(os:getenv("EVISION_PQC_GROUPS", ""))}.

pqc_mode("") -> prefer;
pqc_mode("prefer") -> prefer;
pqc_mode("only") -> only;
pqc_mode("off") -> off;
pqc_mode(Mode) ->
    throw({invalid_config, io_lib:format("Expected EVISION_PQC to be prefer, only or off, got: ~p", [Mode])}).

pqc_groups("") ->
    [x25519mlkem768];
pqc_groups(Value) ->
    Names = [atom_to_list(Group) || Group <- ?PQC_GROUPS],
    Groups = [string:trim(Group) || Group <- string:split(Value, ",", all)],
    case lists:all(fun(Group) -> lists:member(Group, Names) end, Groups) of
        true ->
            [list_to_existing_atom(Group) || Group <- Groups];
        false ->
            throw({invalid_config, io_lib:format(
                "Expected EVISION_PQC_GROUPS to be a comma-separated list of ~ts, got: ~p",
                [lists:join(", ", Names), Value]
            )})
    end.

ssl_capabilities() ->
    #{
        available => ssl:groups(),
        default => ssl:groups(default),
        tls13 => lists:member('tlsv1.3', proplists:get_value(supported, ssl:versions()))
    }.

pqc_ssl_options(off, _Groups, _Capabilities) ->
    {ok, []};
pqc_ssl_options(prefer, Groups, #{available := Available, default := Default, tls13 := true}) ->
    case [Group || Group <- Groups, lists:member(Group, Available)] of
        [] -> {ok, []};
        Supported -> {ok, [{supported_groups, Supported ++ (Default -- Supported)}]}
    end;
%% ssl rejects supported_groups when TLS 1.3 is disabled
pqc_ssl_options(prefer, _Groups, #{tls13 := false}) ->
    {ok, []};
pqc_ssl_options(only, Groups, #{available := Available}) ->
    case [Group || Group <- Groups, lists:member(Group, Available)] of
        [] ->
            [{_Name, _Version, CryptoLibrary} | _] = crypto:info_lib(),
            {error, io_lib:format(
                "The post-quantum TLS mode is only, but Erlang/OTP ~s with ~s supports none of ~p "
                "(Erlang/OTP 28.3+ with OpenSSL 3.5+ is required)",
                [erlang:system_info(otp_release), CryptoLibrary, Groups]
            )};
        Supported ->
            {ok, [{versions, ['tlsv1.3']}, {supported_groups, Supported}]}
    end.

%% httpc's autoredirect follows redirects to plain http. Unlike in mix.exs, the default profile is
%% fine: this runs in its own VM, so no connection opened with other TLS options can be reused.
fetch(URL, only, SSLOptions) ->
    fetch_https_only(URL, SSLOptions, ?MAX_REDIRECTS);
fetch(URL, _Mode, SSLOptions) ->
    handle_response(request(URL, [{ssl, SSLOptions}]), URL).

fetch_https_only(URL, SSLOptions, RedirectsLeft) ->
    case uri_string:parse(URL) of
        #{scheme := "https"} ->
            case request(URL, [{ssl, SSLOptions}, {autoredirect, false}]) of
                {ok, {{_, Status, _}, Headers, _}} = Response when RedirectsLeft > 0 ->
                    case lists:member(Status, ?REDIRECT_STATUSES) andalso lists:keyfind("location", 1, Headers) of
                        {_, Location} ->
                            fetch_https_only(uri_string:resolve(Location, URL), SSLOptions, RedirectsLeft - 1);
                        false ->
                            handle_response(Response, URL)
                    end;
                {error, Reason} ->
                    {error, io_lib:format(
                        "Cannot download file from ~ts: ~0p. The post-quantum TLS mode is only, "
                        "so the server must support one of ~p.",
                        [URL, Reason, proplists:get_value(supported_groups, SSLOptions)]
                    )};
                Response ->
                    handle_response(Response, URL)
            end;
        _ ->
            {error, io_lib:format(
                "Cannot download file from ~ts: the post-quantum TLS mode is only, "
                "so only https URLs are allowed.",
                [URL]
            )}
    end.

request(URL, HTTPOptions) ->
    httpc:request(get, {URL, []}, HTTPOptions, [{body_format, binary}, {max_header_size, 65536}]).

handle_response({ok, {{_, 200, _}, _Headers, Body}}, _URL) ->
    {ok, Body};
handle_response({ok, {{_, Status, _}, _Headers, _Body}}, URL) ->
    {error, io_lib:format("Cannot download file from ~ts: ~p.", [URL, Status])};
handle_response({error, Reason}, URL) ->
    {error, io_lib:format("Cannot download file from ~ts: ~0p.", [URL, Reason])}.

is_already_installed() ->
    case string:find(get_target(), "windows-msvc") of
        nomatch ->
            filelib:is_regular(?EVISION_SO_FILE);
        _ ->
            filelib:is_regular(?EVISION_DLL_FILE)
    end.

install_precompiled_binary_if_available() ->
    try
        install_precompiled_binary()
    catch
        throw:{invalid_config, Message} ->
            io:fwrite("[ERROR] ~ts~n", [Message]),
            %% Compiling from source can't fix the configuration, so the Makefile stops on 2
            erlang:halt(2)
    end.

install_precompiled_binary() ->
    case is_already_installed() of
        false ->
            case is_precompiled_binary_available() of
                {true, Name, TarballFilename, TarballURL, ExpectedAlgo, ExpectedChecksum} ->
                    {CacheDir, _} = get_cached_path(TarballFilename),
                    with_precompiled_lock(precompiled_lock_dir(CacheDir), fun() ->
                        install_precompiled_binary_if_needed(Name, TarballFilename, TarballURL, ExpectedAlgo, ExpectedChecksum)
                    end);
                What ->
                    io:fwrite("[INFO] Cannot find precompiled binary: ~p~n", [What]),
                    exit(failed)
            end;
        true ->
            ok
    end.

install_precompiled_binary_if_needed(Name, TarballFilename, TarballURL, ExpectedAlgo, ExpectedChecksum) ->
    case is_already_installed() of
        true ->
            ok;
        false ->
            case download(TarballURL, TarballFilename, ExpectedAlgo, ExpectedChecksum, false) of
                {_, _, nil} ->
                    exit(failed);
                {TarballFileFullPath, _, ExpectedChecksum} ->
                    file:del_dir_r("tmp_priv"),
                    Status =
                        case erl_tar:extract(TarballFileFullPath, [compressed, {cwd, "tmp_priv"}]) of
                            ok ->
                                file:del_dir_r(?ERLANG_GENERATED_SOURCE_DIR),
                                file:del_dir_r("priv"),
                                TmpSrc = filename:join(["tmp_priv", Name, "erlang_generated"]),
                                TmpPriv = filename:join(["tmp_priv", Name, "priv"]),
                                io:fwrite("[INFO] Moving generated Erlang binding files: ~p => ~p~n", [TmpSrc, ?ERLANG_GENERATED_SOURCE_DIR]),
                                SrcRenameOk = file:rename(TmpSrc, ?ERLANG_GENERATED_SOURCE_DIR),
                                case SrcRenameOk of
                                    {error, SrcError} ->
                                        io:fwrite("[ERROR] Failed to move generated Erlang binding files: ~p~n", [SrcError]);
                                    _ ->
                                        ok
                                end,
                                io:fwrite("[INFO] Moving priv directory: ~p => ~p~n", [TmpPriv, "priv"]),
                                PrivRenameOk = file:rename(TmpPriv, "priv"),
                                case PrivRenameOk of
                                    {error, PrivError} ->
                                        io:fwrite("[ERROR] Failed to move priv directory: ~p~n", [PrivError]);
                                    _ ->
                                        ok
                                end,
                                case {SrcRenameOk, PrivRenameOk} of
                                    {ok, ok} ->
                                        ok;
                                    _ ->
                                        failed
                                end;
                            Error ->
                                io:fwrite("[ERROR] Failed to unarchive tarball file: ~s, error: ~p~n", [TarballFileFullPath, Error]),
                                failed
                        end,
                    file:del_dir_r("tmp_priv"),
                    case Status of
                        failed ->
                            exit(failed);
                        _ ->
                            ok
                    end
            end
    end.
