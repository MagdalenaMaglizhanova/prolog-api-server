
:- encoding(utf8).

:- use_module(library(lists)).
:- use_module(library(filesex)).
:- use_module(library(gensym)).

:- dynamic runtime_dir/1.
:- dynamic current_user/1.
:- dynamic loaded_file/1.
:- dynamic active_file/2.
:- dynamic file_module/2.

% =========================================================
% INITIALIZATION
% =========================================================

:- initialization(init).

init :-
    retractall(runtime_dir(_)),
    retractall(current_user(_)),
    retractall(loaded_file(_)),
    retractall(active_file(_, _)),
    retractall(file_module(_, _)),
    writeln('Prolog isolated workspace initialized.').


% =========================================================
% SESSION MANAGEMENT
% =========================================================

init_session :-
    init_session(anonymous).

init_session(UserId) :-
    unload_all,
    retractall(current_user(_)),
    assertz(current_user(UserId)),
    format('Session initialized for user: ~w~n', [UserId]).

end_session :-
    unload_all,
    retractall(runtime_dir(_)),
    retractall(current_user(_)),
    writeln('Session ended.').

end_session(UserId) :-
    (   current_user(UserId)
    ->  end_session
    ;   format('[ERROR] Session does not belong to user: ~w~n', [UserId]),
        fail
    ).

list_sessions :-
    (   current_user(UserId)
    ->  format('Active user session: ~w~n', [UserId])
    ;   writeln('No active session')
    ).


% =========================================================
% DOMAIN CONFIGURATION
% =========================================================

set_runtime_dir(Dir) :-
    atom(Dir),
    exists_directory(Dir),
    !,
    unload_all,
    retractall(runtime_dir(_)),
    assertz(runtime_dir(Dir)),
    format('Runtime directory configured: ~w~n', [Dir]).

set_runtime_dir(Dir) :-
    format('[ERROR] Invalid or missing runtime directory: ~w~n', [Dir]),
    fail.


% =========================================================
% HELP
% =========================================================

help :-
    writeln('========================================'),
    writeln('PROLOG SYSTEM COMMANDS'),
    writeln('========================================'),
    writeln('DOMAIN KNOWLEDGE:'),
    writeln('  load_all.'),
    writeln(''),
    writeln('FILE MANAGEMENT:'),
    writeln('  list_files.'),
    writeln('  list_loaded_files.'),
    writeln('  consult_file(File).'),
    writeln('  reconsult_file(File).'),
    writeln('  unload_file(File).'),
    writeln('  unload_all.'),
    writeln('  switch_file(File).'),
    writeln(''),
    writeln('KNOWLEDGE MANAGEMENT:'),
    writeln('  clear_all_facts.'),
    writeln(''),
    writeln('INFORMATION:'),
    writeln('  current_file.'),
    writeln('  list_predicates.'),
    writeln('  session_info.'),
    writeln('  list_sessions.'),
    writeln('  show_thread.'),
    writeln(''),
    writeln('EXECUTION:'),
    writeln('  run_active_goal(Goal).'),
    writeln('  execute_query(Goal).'),
    writeln('  Execute any valid Prolog query.'),
    writeln('========================================').


% =========================================================
% FILE UTILITIES
% =========================================================

valid_pl_filename(File) :-
    atom(File),
    file_base_name(File, File),
    file_name_extension(_, Extension, File),
    downcase_atom(Extension, pl).

find_pl_files(Directory, Files) :-
    (   exists_directory(Directory)
    ->
        directory_files(Directory, AllFiles),
        include(valid_pl_filename, AllFiles, Files0),
        sort(Files0, Files)
    ;
        Files = []
    ).

find_file_path(File, Path) :-
    valid_pl_filename(File),
    runtime_dir(Dir),
    directory_file_path(Dir, File, Candidate),
    exists_file(Candidate),
    !,
    absolute_file_name(Candidate, Path).


% =========================================================
% MODULE MANAGEMENT
% =========================================================

create_file_module(Module) :-
    gensym(ideas_student_, Module).

file_module_for_path(Path, Module) :-
    file_module(Path, Module),
    !.

file_module_for_path(_, Module) :-
    create_file_module(Module).


% =========================================================
% LOAD ALL DOMAIN FILES
% =========================================================

load_all :-
    (   runtime_dir(Dir)
    ->
        true
    ;
        writeln('[ERROR] Domain directory is not configured.'),
        fail
    ),

    (   exists_directory(Dir)
    ->
        find_pl_files(Dir, Files),
        length(Files, Total),

        (   Total > 0
        ->
            format('Loading ~d Prolog file(s)...~n', [Total]),
            load_domain_files(Files, Loaded, Failed),
            length(Loaded, LoadedCount),
            length(Failed, FailedCount),

            format('Loaded: ~d/~d~n', [LoadedCount, Total]),

            (   FailedCount > 0
            ->
                format(
                    '[ERROR] Failed to load ~d file(s): ~w~n',
                    [FailedCount, Failed]
                ),
                fail
            ;
                format(
                    '[OK] All ~d Prolog file(s) loaded successfully.~n',
                    [LoadedCount]
                )
            )
        ;
            format(
                '[ERROR] No Prolog files found in: ~w~n',
                [Dir]
            ),
            fail
        )
    ;
        format('[ERROR] Directory not found: ~w~n', [Dir]),
        fail
    ).

load_domain_files([], [], []).

load_domain_files([File|Rest], Loaded, Failed) :-
    (   catch(
            consult_file(File),
            Error,
            (
                format('[ERROR] Loading ~w: ~w~n', [File, Error]),
                fail
            )
        )
    ->
        Loaded = [File|LoadedRest],
        Failed = FailedRest
    ;
        Loaded = LoadedRest,
        Failed = [File|FailedRest]
    ),
    load_domain_files(Rest, LoadedRest, FailedRest).


% =========================================================
% LOAD A PROLOG FILE INTO ITS OWN MODULE
% =========================================================

load_prolog_file(Path) :-
    (   loaded_file(Path)
    ->
        file_base_name(Path, File),
        file_module(Path, Module),

        retractall(active_file(_, _)),
        assertz(active_file(File, Path)),

        format('[INFO] Already loaded: ~w~n', [File]),
        format('[INFO] Active module: ~w~n', [Module])

    ;
        file_module_for_path(Path, Module),

        catch(
            load_files(Path, [if(true), module(Module)]),
            Error,
            (
                format('[ERROR] Loading ~w: ~w~n', [Path, Error]),
                fail
            )
        ),

        assertz(loaded_file(Path)),
        assertz(file_module(Path, Module)),

        file_base_name(Path, File),

        retractall(active_file(_, _)),
        assertz(active_file(File, Path)),

        format('[OK] Loaded: ~w~n', [File]),
        format('[INFO] Isolated module: ~w~n', [Module])
    ).


% =========================================================
% CONSULT FILE
% =========================================================

consult_file(File) :-
    (   find_file_path(File, Path)
    ->
        load_prolog_file(Path)
    ;
        format('[ERROR] File not found: ~w~n', [File]),
        fail
    ).

consult_file(File, UserId) :-
    (   current_user(UserId)
    ->
        consult_file(File)
    ;
        format(
            '[ERROR] Session does not belong to user: ~w~n',
            [UserId]
        ),
        fail
    ).


% =========================================================
% RECONSULT FILE
% =========================================================

reconsult_file(File) :-
    (   find_file_path(File, Path)
    ->
        (   loaded_file(Path)
        ->  unload_file(File)
        ;   true
        ),

        consult_file(File),
        format('[OK] File reloaded: ~w~n', [File])
    ;
        format('[ERROR] File not found: ~w~n', [File]),
        fail
    ).

reconsult_file(File, UserId) :-
    (   current_user(UserId)
    ->
        reconsult_file(File)
    ;
        format(
            '[ERROR] Session does not belong to user: ~w~n',
            [UserId]
        ),
        fail
    ).


% =========================================================
% UNLOAD FILES
% =========================================================

unload_file(File) :-
    (   loaded_file(Path),
        file_base_name(Path, File)
    ->
        catch(
            system:unload_file(Path),
            Error,
            format('[WARNING] Unload warning: ~w~n', [Error])
        ),

        retractall(loaded_file(Path)),
        retractall(file_module(Path, _)),
        retractall(active_file(File, Path)),

        format('[OK] Unloaded: ~w~n', [File])
    ;
        format('[INFO] File is not loaded: ~w~n', [File])
    ).

unload_all :-
    findall(Path, loaded_file(Path), Files),

    forall(
        member(Path, Files),
        catch(
            system:unload_file(Path),
            Error,
            format(
                '[WARNING] Could not unload ~w: ~w~n',
                [Path, Error]
            )
        )
    ),

    retractall(loaded_file(_)),
    retractall(file_module(_, _)),
    retractall(active_file(_, _)),

    length(Files, Count),
    format('Unloaded ~d file(s).~n', [Count]).


% =========================================================
% SWITCH ACTIVE FILE
% =========================================================

switch_file(NewFile) :-
    (   active_file(CurrentFile, _)
    ->
        format(
            'Switching from ~w to ~w~n',
            [CurrentFile, NewFile]
        )
    ;
        true
    ),

    consult_file(NewFile).


% =========================================================
% CLEAR DYNAMIC FACTS IN ACTIVE MODULE
% =========================================================

clear_all_facts :-
    (   active_file(File, Path),
        file_module(Path, Module)
    ->
        findall(
            Name/Arity,
            (
                current_predicate(Module:Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(Module:Head, dynamic),
                predicate_property(Module:Head, file(Path))
            ),
            Predicates0
        ),

        sort(Predicates0, Predicates),

        (   Predicates = []
        ->
            format('No dynamic predicates found in ~w~n', [File])
        ;
            forall(
                member(Name/Arity, Predicates),
                (
                    functor(Head, Name, Arity),
                    retractall(Module:Head)
                )
            ),

            length(Predicates, Count),
            format(
                'Cleared ~d dynamic predicate(s) in ~w~n',
                [Count, File]
            )
        )
    ;
        writeln('[INFO] No active file selected.')
    ).


% =========================================================
% LIST ALL FILES IN CURRENT DOMAIN
% =========================================================

list_files :-
    (   runtime_dir(Dir)
    ->
        find_pl_files(Dir, Files),

        (   Files = []
        ->
            writeln('No Prolog files found in current domain.')
        ;
            length(Files, Count),
            format('Available Prolog files (~d):~n', [Count]),

            forall(
                member(File, Files),
                print_file_status(File)
            )
        )
    ;
        writeln('[ERROR] No domain directory configured.')
    ).


print_file_status(File) :-
    (   find_file_path(File, Path),
        loaded_file(Path),
        file_module(Path, Module)
    ->
        (   active_file(File, Path)
        ->  Status = active
        ;   Status = loaded
        ),

        format(
            '  - ~w [~w, ~w]~n',
            [File, Status, Module]
        )
    ;
        format('  - ~w [not loaded]~n', [File])
    ).


% =========================================================
% LIST ONLY LOADED FILES
% =========================================================

list_loaded_files :-
    findall(File, loaded_file_with_name(File), Files0),
    sort(Files0, Files),

    (   Files = []
    ->
        writeln('No files loaded.')
    ;
        length(Files, Count),
        format('Loaded files (~d):~n', [Count]),
        forall(
            member(File, Files),
            print_loaded_file(File)
        )
    ).

print_loaded_file(File) :-
    file_module_for_name(File, Module),

    (   active_file(File, _)
    ->  Status = active
    ;   Status = loaded
    ),

    format(
        '  - ~w [~w, ~w]~n',
        [File, Status, Module]
    ).

loaded_file_with_name(File) :-
    loaded_file(Path),
    file_base_name(Path, File).

file_module_for_name(File, Module) :-
    loaded_file(Path),
    file_base_name(Path, File),
    file_module(Path, Module),
    !.


% =========================================================
% CURRENT FILE
% =========================================================

current_file :-
    (   active_file(File, Path),
        file_module(Path, Module)
    ->
        format('Active file: ~w~n', [File]),
        format('Active module: ~w~n', [Module])
    ;
        writeln('No active file.')
    ).


% =========================================================
% LIST PREDICATES IN ACTIVE FILE
% =========================================================

list_predicates :-
    (   active_file(File, Path),
        file_module(Path, Module)
    ->
        findall(
            Name/Arity,
            (
                current_predicate(Module:Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(Module:Head, file(Path))
            ),
            Predicates0
        ),

        sort(Predicates0, Predicates),

        (   Predicates = []
        ->
            format('No predicates found in ~w~n', [File])
        ;
            length(Predicates, Count),
            format(
                'Predicates in ~w (~d):~n',
                [File, Count]
            ),

            forall(
                member(Name/Arity, Predicates),
                format('  ~w/~w~n', [Name, Arity])
            )
        )
    ;
        writeln('No active file selected.')
    ).


% =========================================================
% SESSION INFORMATION
% =========================================================

session_info :-
    (   current_user(UserId)
    ->
        format('Current user: ~w~n', [UserId]),

        (   runtime_dir(Dir)
        ->  format('Current domain directory: ~w~n', [Dir])
        ;   writeln('No domain selected.')
        ),

        list_files
    ;
        writeln('No active session.')
    ).


% =========================================================
% THREAD INFORMATION
% =========================================================

show_thread :-
    thread_self(ThreadId),
    format('Current thread: ~w~n', [ThreadId]).


% =========================================================
% SYSTEM COMMANDS
% =========================================================

system_command(help/0).
system_command(load_all/0).
system_command(consult_file/1).
system_command(consult_file/2).
system_command(reconsult_file/1).
system_command(reconsult_file/2).
system_command(unload_file/1).
system_command(unload_all/0).
system_command(switch_file/1).
system_command(clear_all_facts/0).
system_command(list_files/0).
system_command(list_loaded_files/0).
system_command(current_file/0).
system_command(list_predicates/0).
system_command(session_info/0).
system_command(list_sessions/0).
system_command(show_thread/0).
system_command(init_session/0).
system_command(init_session/1).
system_command(end_session/0).
system_command(end_session/1).
system_command(set_runtime_dir/1).


% =========================================================
% QUERY EXECUTION
% =========================================================

execute_query(Goal) :-
    run_active_goal(Goal).


% =========================================================
% EXECUTE SYSTEM COMMANDS OR ACTIVE FILE QUERIES
% =========================================================

run_active_goal(Goal) :-
    callable(Goal),
    functor(Goal, Name, Arity),

    (   system_command(Name/Arity)
    ->
        % Системните команди се изпълняват в user контекста.
        % Не изискват избран активен файл.
        call(user:Goal)

    ;
        % Обикновените заявки се изпълняват само
        % в модула на текущо избрания файл.
        execute_in_active_module(Goal)
    ).


% =========================================================
% EXECUTE QUERY ONLY IN ACTIVE FILE
% =========================================================

execute_in_active_module(Goal) :-
    callable(Goal),
    functor(Goal, Name, Arity),

    (   active_file(File, Path),
        file_module(Path, Module)
    ->
        (   module_defines_goal(Module, Goal)
        ->
            format(
                '[INFO] Executing ~w/~w in ~w (~w)~n',
                [Name, Arity, File, Module]
            ),

            call(Module:Goal)
        ;
            format(
                '[ERROR] Predicate ~w/~w is not defined in active file ~w.~n',
                [Name, Arity, File]
            ),
            fail
        )
    ;
        writeln('[ERROR] No active file selected.'),
        fail
    ).


% =========================================================
% CHECK WHETHER MODULE DEFINES PREDICATE
% =========================================================

module_defines_goal(Module, Goal) :-
    functor(Goal, Name, Arity),
    current_predicate(Module:Name/Arity),
    predicate_property(Module:Goal, defined).


% =========================================================
% EXECUTE COMMAND IN USER CONTEXT
% =========================================================

with_user(UserId, Command) :-
    (   current_user(UserId)
    ->
        catch(
            call(Command),
            Error,
            (
                format('[ERROR] ~w~n', [Error]),
                fail
            )
        )
    ;
        format(
            '[ERROR] No active session for user: ~w~n',
            [UserId]
        ),
        fail
    ).
