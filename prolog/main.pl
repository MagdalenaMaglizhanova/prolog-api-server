
:- encoding(utf8).

:- dynamic runtime_dir/1.
:- dynamic active_sessions/1.
:- dynamic loaded_file/1.
:- dynamic active_file/1.

% ========================================
% SYSTEM CONFIGURATION
% ========================================

% Each user has a separate SWI-Prolog process.
% Therefore, session state is process-local.

% ========================================
% RUNTIME DIRECTORY
% ========================================

set_runtime_dir(Dir) :-
    (   atom(Dir)
    ->  true
    ;   throw(error(type_error(atom, Dir), set_runtime_dir/1))
    ),
    (   exists_directory(Dir)
    ->  retractall(runtime_dir(_)),
        assertz(runtime_dir(Dir)),
        format('Runtime dir set to: ~w~n', [Dir])
    ;   throw(error(existence_error(directory, Dir), set_runtime_dir/1))
    ).

get_runtime_dir(Dir) :-
    (   runtime_dir(Dir)
    ->  true
    ;   throw(error(existence_error(runtime_directory, runtime_dir/1),
                    get_runtime_dir/1))
    ).

% ========================================
% HELP
% ========================================

help :-
    writeln('HELP - Commands'),
    writeln('========================================'),
    writeln('FILE MANAGEMENT:'),
    writeln('  help.                    - Show this help'),
    writeln('  load_all.                - Load all .pl files'),
    writeln('  consult_file(File).      - Load specific file'),
    writeln('  reconsult_file(File).    - Reload file'),
    writeln('  unload_file(File).       - Unload specific file'),
    writeln('  unload_all.              - Unload all files'),
    writeln('  clear_all_facts.         - Clear dynamic facts'),
    writeln('  list_files.              - List loaded files'),
    writeln('  current_file.            - Show active file'),
    writeln('  list_predicates.         - List dynamic predicates'),
    writeln('  init_session.            - Initialize session'),
    writeln('  end_session.             - End session'),
    writeln('  list_sessions.           - List active sessions'),
    writeln('EXECUTION:'),
    writeln('  Any Prolog query (e.g. fly(X)).'),
    writeln('========================================').

% ========================================
% SESSION MANAGEMENT
% ========================================

init_session :-
    retractall(loaded_file(_)),
    retractall(active_file(_)),
    thread_self(ThreadId),
    register_session(ThreadId),
    format('Session initialized for thread: ~w~n', [ThreadId]).

init_session(UserId) :-
    retractall(loaded_file(_)),
    retractall(active_file(_)),
    register_session(UserId),
    format('Session initialized for user: ~w~n', [UserId]).

register_session(SessionId) :-
    (   active_sessions(Sessions)
    ->  (   memberchk(SessionId, Sessions)
        ->  true
        ;   retractall(active_sessions(_)),
            assertz(active_sessions([SessionId|Sessions]))
        )
    ;   assertz(active_sessions([SessionId]))
    ).

end_session :-
    thread_self(ThreadId),
    retractall(loaded_file(_)),
    retractall(active_file(_)),
    unregister_session(ThreadId),
    format('Session ended for thread: ~w~n', [ThreadId]).

end_session(UserId) :-
    retractall(loaded_file(_)),
    retractall(active_file(_)),
    unregister_session(UserId),
    format('Session ended for user: ~w~n', [UserId]).

unregister_session(SessionId) :-
    (   active_sessions(Sessions)
    ->  delete(Sessions, SessionId, NewSessions),
        retractall(active_sessions(_)),
        (   NewSessions = []
        ->  true
        ;   assertz(active_sessions(NewSessions))
        )
    ;   true
    ).

list_sessions :-
    (   active_sessions(Sessions)
    ->  length(Sessions, Count),
        format('Active sessions (~d): ~w~n', [Count, Sessions])
    ;   writeln('No active sessions')
    ).

% ========================================
% FILE VALIDATION
% ========================================

has_pl_extension(File) :-
    file_name_extension(_, pl, File).

resolve_runtime_file(File, Path) :-
    get_runtime_dir(Dir),
    (   atom(File)
    ->  true
    ;   throw(error(type_error(atom, File), resolve_runtime_file/2))
    ),
    file_name_extension(_, pl, File),
    directory_file_path(Dir, File, Path).

% ========================================
% FILE LOADING
% ========================================

load_all :-
    get_runtime_dir(Dir),
    directory_files(Dir, Entries),
    include(has_pl_extension, Entries, PlFiles),
    sort(PlFiles, SortedFiles),
    length(SortedFiles, Total),

    format('Loading ~d file(s) from ~w...~n', [Total, Dir]),

    load_files_report(SortedFiles, Loaded, Failed),

    length(Loaded, LoadedCount),
    length(Failed, FailedCount),

    format('Loaded: ~d/~d file(s)~n', [LoadedCount, Total]),

    (   FailedCount =:= 0
    ->  format('✓ All ~d files loaded successfully~n', [LoadedCount])
    ;   format('ERROR: ~d file(s) failed to load: ~w~n',
               [FailedCount, Failed]),
        throw(error(prolog_file_loading_failed(Failed),
                    load_all/0))
    ).

load_files_report([], [], []).

load_files_report([File|Rest], Loaded, Failed) :-
    (   catch(consult_file_silent(File), Error,
              (format('[ERROR] ~w: ~w~n', [File, Error]), fail))
    ->  Loaded = [File|LoadedRest],
        Failed = FailedRest
    ;   Loaded = LoadedRest,
        Failed = [File|FailedRest]
    ),
    load_files_report(Rest, LoadedRest, FailedRest).

consult_file_silent(File) :-
    resolve_runtime_file(File, Path),
    exists_file(Path),
    consult(Path),
    (   loaded_file(File)
    ->  true
    ;   assertz(loaded_file(File))
    ),
    retractall(active_file(_)),
    assertz(active_file(File)).

consult_file(File) :-
    resolve_runtime_file(File, Path),
    (   exists_file(Path)
    ->  (   catch(consult(Path), Error,
                  (format('[ERROR] ~w: ~w~n', [File, Error]), fail))
        ->  mark_file_loaded(File),
            format('[OK] ~w loaded~n', [File])
        ;   format('[WARNING] Failed to load ~w~n', [File]),
            fail
        )
    ;   format('[ERROR] File not found: ~w~n', [File]),
        fail
    ).

mark_file_loaded(File) :-
    (   loaded_file(File)
    ->  true
    ;   assertz(loaded_file(File))
    ),
    retractall(active_file(_)),
    assertz(active_file(File)).

consult_file(File, UserId) :-
    init_session(UserId),
    consult_file(File).

% ========================================
% FILE UNLOADING
% ========================================

unload_file(File) :-
    (   loaded_file(File)
    ->  resolve_runtime_file(File, Path),
        (   active_file(File)
        ->  retractall(active_file(_))
        ;   true
        ),
        retractall(loaded_file(File)),
        (   catch(unload_file(Path), _, fail)
        ->  true
        ;   true
        ),
        abolish_all_tables,
        format('✓ Unloaded: ~w~n', [File])
    ;   format('File not registered as loaded: ~w~n', [File])
    ).

unload_file(File, UserId) :-
    init_session(UserId),
    unload_file(File).

unload_all :-
    findall(File, loaded_file(File), Files),
    unload_all_files(Files),
    retractall(loaded_file(_)),
    retractall(active_file(_)),
    abolish_all_tables,
    length(Files, Count),
    format('✓ Unloaded ~d file(s)~n', [Count]).

unload_all_files([]).

unload_all_files([File|Rest]) :-
    (   catch(
            (
                resolve_runtime_file(File, Path),
                unload_file(Path)
            ),
            Error,
            format('[WARNING] Could not unload ~w: ~w~n',
                   [File, Error])
        )
    ->  true
    ;   true
    ),
    unload_all_files(Rest).

unload_all(UserId) :-
    init_session(UserId),
    unload_all.

% ========================================
% RECONSULT
% ========================================

reconsult_file(File) :-
    resolve_runtime_file(File, Path),
    (   exists_file(Path)
    ->  (   catch(consult(Path), Error,
                  (format('[ERROR] ~w: ~w~n', [File, Error]), fail))
        ->  mark_file_loaded(File),
            format('[OK] ~w reloaded~n', [File])
        ;   format('[WARNING] Failed to reload ~w~n', [File]),
            fail
        )
    ;   format('[ERROR] File not found: ~w~n', [File]),
        fail
    ).

reconsult_file(File, UserId) :-
    init_session(UserId),
    reconsult_file(File).

% ========================================
% FILE SWITCHING
% ========================================

switch_file(NewFile) :-
    (   active_file(CurrentFile)
    ->  format('Switching from ~w to ~w~n', [CurrentFile, NewFile]),
        unload_file(CurrentFile)
    ;   true
    ),
    consult_file(NewFile).

switch_file(NewFile, UserId) :-
    init_session(UserId),
    switch_file(NewFile).

% ========================================
% KNOWLEDGE BASE MANAGEMENT
% ========================================

clear_all_facts :-
    (   active_file(File)
    ->  findall(
            Name/Arity,
            (
                current_predicate(Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(Head, dynamic),
                \+ predicate_property(Head, imported_from(_))
            ),
            Predicates
        ),
        clear_dynamic_predicates(Predicates, Count),
        format('✓ Cleared ~d dynamic predicate(s) from ~w~n',
               [Count, File]),
        abolish_all_tables
    ;   writeln('No active file selected')
    ).

clear_dynamic_predicates(Predicates, Count) :-
    clear_dynamic_predicates_(Predicates, 0, Count).

clear_dynamic_predicates_([], Count, Count).

clear_dynamic_predicates_([Name/Arity|Rest], Acc, Count) :-
    functor(Head, Name, Arity),
    (   catch(retractall(Head), _, fail)
    ->  NewAcc is Acc + 1
    ;   NewAcc = Acc
    ),
    clear_dynamic_predicates_(Rest, NewAcc, Count).

clear_all_facts(UserId) :-
    init_session(UserId),
    clear_all_facts.

% ========================================
% INFORMATION COMMANDS
% ========================================

list_files :-
    findall(File, loaded_file(File), Files),
    (   Files = []
    ->  writeln('No files loaded')
    ;   length(Files, Count),
        format('Loaded files (~d):~n', [Count]),
        forall(
            member(File, Files),
            format('  - ~w~n', [File])
        )
    ).

list_files(UserId) :-
    init_session(UserId),
    list_files.

current_file :-
    (   active_file(File)
    ->  format('Active file: ~w~n', [File])
    ;   writeln('No active file')
    ).

current_file(UserId) :-
    init_session(UserId),
    current_file.

list_predicates :-
    (   active_file(File)
    ->  findall(
            Name/Arity,
            (
                current_predicate(Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(Head, dynamic),
                \+ predicate_property(Head, imported_from(_))
            ),
            Predicates
        ),
        (   Predicates = []
        ->  format('No dynamic predicates in ~w~n', [File])
        ;   length(Predicates, Count),
            format('Dynamic predicates in ~w (~d):~n',
                   [File, Count]),
            forall(
                member(Name/Arity, Predicates),
                format('  ~w/~w~n', [Name, Arity])
            )
        )
    ;   writeln('No active file selected')
    ).

list_predicates(UserId) :-
    init_session(UserId),
    list_predicates.

% ========================================
% UTILITY PREDICATES
% ========================================

show_thread :-
    thread_self(ThreadId),
    format('Current thread: ~w~n', [ThreadId]).

session_info :-
    thread_self(ThreadId),
    (   active_sessions(Sessions),
        memberchk(ThreadId, Sessions)
    ->  format('Session active for thread: ~w~n', [ThreadId]),
        list_files
    ;   format('No active session for thread: ~w~n', [ThreadId])
    ).

with_user(UserId, Command) :-
    init_session(UserId),
    catch(
        call(Command),
        Error,
        format('Error executing command for user ~w: ~w~n',
               [UserId, Error])
    ).

cleanup_sessions :-
    thread_self(CurrentThread),
    (   active_sessions(Sessions)
    ->  findall(
            Thread,
            (
                member(Thread, Sessions),
                Thread \= CurrentThread,
                \+ thread_property(Thread, status(_))
            ),
            Stale
        ),
        forall(
            member(Thread, Stale),
            unregister_session(Thread)
        )
    ;   true
    ).

% ========================================
% INITIALIZATION
% ========================================

:- initialization(init).

init :-
    retractall(active_sessions(_)),
    retractall(loaded_file(_)),
    retractall(active_file(_)),
    format('Prolog multi-user system initialized~n').
