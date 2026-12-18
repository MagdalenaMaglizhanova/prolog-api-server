
% ================================================================
% IDEAS Prolog Runtime
%
% One SWI-Prolog process per IDEAS user.
%
% A domain contains multiple Prolog files.
% Every file is loaded into its own independent module.
%
% All files can remain loaded, but ONLY ONE file is active.
% All ordinary queries, including start/0, are executed
% exclusively in the active file's module.
%
% Workflow:
%   1. set_runtime_dir('/path/to/domain').
%   2. load_all.
%   3. consult_file('bird.pl').
%   4. start.
%
% Switching files changes the active module only.
% ================================================================

:- encoding(utf8).

:- use_module(library(lists)).
:- use_module(library(filesex)).

:- dynamic runtime_dir/1.
:- dynamic active_sessions/1.
:- dynamic loaded_file/3.
:- dynamic active_file/1.
:- dynamic active_module/1.


% ================================================================
% SYSTEM COMMANDS
% ================================================================

system_command(set_runtime_dir/1).
system_command(init_session/0).
system_command(init_session/1).
system_command(end_session/0).
system_command(end_session/1).
system_command(help/0).
system_command(load_all/0).
system_command(consult_file/1).
system_command(reconsult_file/1).
system_command(unload_file/1).
system_command(unload_all/0).
system_command(clear_all_facts/0).
system_command(list_files/0).
system_command(current_file/0).
system_command(list_predicates/0).
system_command(list_sessions/0).
system_command(switch_file/1).
system_command(show_thread/0).
system_command(session_info/0).


% ================================================================
% COMMAND ROUTING
% ================================================================

% System commands execute in the runtime.
% All other commands execute ONLY in the active file module.

execute_query(Goal) :-
    nonvar(Goal),
    functor(Goal, Name, Arity),
    system_command(Name/Arity),
    !,
    dispatch_system(Goal).

execute_query(Goal) :-
    (
        active_module(Module)
        ->
        call(Module:Goal)
        ;
        throw(
            error(
                existence_error(active_prolog_module, none),
                context(
                    execute_query/1,
                    'Select a Prolog file using consult_file/1 first.'
                )
            )
        )
    ).


% ================================================================
% SYSTEM COMMAND DISPATCH
% ================================================================

% Do not call the built-in unload_file/1 directly as a
% teaching-file command. Route it through our own helper.

dispatch_system(unload_file(File)) :-
    !,
    unload_one_file(File).

dispatch_system(Goal) :-
    call(user:Goal).


% ================================================================
% API COMMAND EXECUTION
% ================================================================

% Called by the ordinary Node.js command endpoint.

api_execute_atom(Atom) :-
    catch(
        (
            read_term_from_atom(
                Atom,
                Goal,
                [variable_names(Names)]
            ),
            api_execute_goal(Goal, Names)
        ),
        Error,
        (
            print_message(error, Error),
            writeln('PROLOG_COMMAND_ERROR')
        )
    ).


% System commands are executed once.

api_execute_goal(Goal, _Names) :-
    nonvar(Goal),
    functor(Goal, Name, Arity),
    system_command(Name/Arity),
    !,
    (
        once(execute_query(Goal))
        ->
        writeln('true.')
        ;
        writeln('false.')
    ).


% Ordinary queries are evaluated ONLY in the active module.

api_execute_goal(Goal, Names) :-
    findall(
        Names,
        execute_query(Goal),
        Solutions
    ),
    (
        Solutions = []
        ->
        writeln('false.')
        ;
        (
            Names = []
            ->
            writeln('true.')
            ;
            write('Solutions: '),
            write_term(
                Solutions,
                [
                    quoted(true),
                    portray(true),
                    numbervars(true)
                ]
            ),
            nl
        )
    ).


% ================================================================
% INTERACTIVE EXECUTION
% ================================================================

% Used by the Node.js interactive endpoint.
%
% IMPORTANT:
% Interactive commands are also routed through execute_query/1.
% Therefore start/0 is executed ONLY in the active module.
%
% This supports teaching predicates that wait for input.

api_execute_interactive_atom(Atom) :-
    catch(
        (
            read_term_from_atom(
                Atom,
                Goal,
                [variable_names(_Names)]
            ),
            (
                execute_query(Goal)
                ->
                true
                ;
                writeln('false.')
            )
        ),
        Error,
        (
            print_message(error, Error),
            writeln('PROLOG_COMMAND_ERROR')
        )
    ).


% ================================================================
% SESSION MANAGEMENT
% ================================================================

set_runtime_dir(Dir0) :-
    normalize_path_atom(Dir0, Dir),

    (
        exists_directory(Dir)
        ->
        true
        ;
        throw(
            error(
                existence_error(directory, Dir),
                _
            )
        )
    ),

    % A new domain directory means a new file selection.
    unload_all,

    retractall(runtime_dir(_)),
    assertz(runtime_dir(Dir)),

    format(
        'Runtime directory set: ~w~n',
        [Dir]
    ).


normalize_path_atom(Value, Atom) :-
    (
        atom(Value)
        ->
        Atom = Value
        ;
        string(Value)
        ->
        atom_string(Atom, Value)
        ;
        throw(
            error(
                type_error(atom, Value),
                _
            )
        )
    ).


init_session :-
    init_session(anonymous).


init_session(UserId) :-
    unload_all,

    (
        active_sessions(Users0)
        ->
        (
            memberchk(UserId, Users0)
            ->
            Users = Users0
            ;
            Users = [UserId|Users0]
        )
        ;
        Users = [UserId]
    ),

    retractall(active_sessions(_)),
    assertz(active_sessions(Users)),

    format(
        'Session initialized for user: ~w~n',
        [UserId]
    ).


end_session :-
    unload_all,
    retractall(runtime_dir(_)),
    retractall(active_sessions(_)),
    writeln('Session ended.').


end_session(UserId) :-
    unload_all,
    retractall(runtime_dir(_)),

    (
        active_sessions(Users0)
        ->
        delete(Users0, UserId, Users),
        retractall(active_sessions(_)),
        (
            Users = []
            ->
            true
            ;
            assertz(active_sessions(Users))
        )
        ;
        true
    ),

    format(
        'Session ended for user: ~w~n',
        [UserId]
    ).


list_sessions :-
    (
        active_sessions(Users)
        ->
        length(Users, Count),
        format(
            'Active sessions (~d): ~w~n',
            [Count, Users]
        )
        ;
        writeln('No active sessions.')
    ).


% ================================================================
% FILE NAME VALIDATION
% ================================================================

normalize_file_name(File0, File) :-
    (
        atom(File0)
        ->
        File = File0
        ;
        string(File0)
        ->
        atom_string(File, File0)
        ;
        throw(
            error(
                type_error(atom, File0),
                _
            )
        )
    ),

    (
        valid_pl_name(File)
        ->
        true
        ;
        throw(
            error(
                domain_error(prolog_file_name, File0),
                _
            )
        )
    ).


% Only simple .pl filenames are allowed.
% Directory traversal and path separators are rejected.

valid_pl_name(File) :-
    atom(File),
    file_name_extension(Base, pl, File),
    Base \== '',
    \+ sub_atom(File, _, _, _, '/'),
    \+ sub_atom(File, _, _, _, '\\'),
    File \== '.',
    File \== '..'.


% ================================================================
% MODULE MANAGEMENT
% ================================================================

% Each filename receives a stable module name.
% The same file always maps to the same module.

module_for_file(File0, Module) :-
    normalize_file_name(File0, File),
    term_hash(File, Hash),
    format(
        atom(Module),
        'ideas_file_~d',
        [Hash]
    ).


% Resolve a filename inside the selected domain directory.

resolve_file(File0, File, Path) :-
    normalize_file_name(File0, File),

    (
        runtime_dir(Dir)
        ->
        true
        ;
        throw(
            error(
                existence_error(runtime_directory, unset),
                _
            )
        )
    ),

    directory_file_path(Dir, File, Path),

    (
        exists_file(Path)
        ->
        true
        ;
        throw(
            error(
                existence_error(source_sink, Path),
                _
            )
        )
    ).


% ================================================================
% LOAD ONE FILE
% ================================================================

% Loads a file into its own module.
% Loading a file does NOT activate it.

load_one_file(File0) :-
    resolve_file(File0, File, Path),

    % Remove an older version first.
    (
        loaded_file(File, _, _)
        ->
        unload_one_file(File)
        ;
        true
    ),

    module_for_file(File, Module),

    catch(
        load_files(
            Path,
            [
                module(Module),
                if(true)
            ]
        ),
        Error,
        (
            catch(unload_file(Path), _, true),

            format(
                '[ERROR] Could not load ~w: ~q~n',
                [File, Error]
            ),

            throw(Error)
        )
    ),

    assertz(
        loaded_file(File, Module, Path)
    ),

    format(
        '[OK] Loaded ~w into module ~w~n',
        [File, Module]
    ).


% ================================================================
% LOAD ALL FILES IN THE SELECTED DOMAIN
% ================================================================

% All files are loaded independently.
% No file is activated automatically.

load_all :-
    (
        runtime_dir(Dir)
        ->
        true
        ;
        throw(
            error(
                existence_error(runtime_directory, unset),
                _
            )
        )
    ),

    directory_files(Dir, Entries),
    include(pl_entry, Entries, Files0),
    sort(Files0, Files),

    % Clear previous domain files.
    unload_all,

    (
        Files = []
        ->
        writeln('No .pl files found in the selected domain.')
        ;
        load_files_list(
            Files,
            0,
            Loaded,
            Failed
        ),

        % Loading a domain never selects a teaching file.
        deactivate_file,

        format(
            'Load summary: ~d loaded, ~d failed.~n',
            [Loaded, Failed]
        ),

        (
            Failed =:= 0
            ->
            writeln('All files loaded successfully.')
            ;
            throw(
                error(
                    domain_error(all_files_loaded, Failed),
                    context(
                        load_all/0,
                        'Some teaching files could not be loaded.'
                    )
                )
            )
        )
    ).


pl_entry(File) :-
    atom(File),
    file_name_extension(Base, pl, File),
    Base \== ''.


load_files_list([], Loaded, Loaded, 0).

load_files_list(
    [File|Rest],
    Loaded0,
    Loaded,
    Failed
) :-
    (
        catch(
            load_one_file(File),
            Error,
            (
                format(
                    '[ERROR] ~w: ~q~n',
                    [File, Error]
                ),
                fail
            )
        )
        ->
        Loaded1 is Loaded0 + 1,

        load_files_list(
            Rest,
            Loaded1,
            Loaded,
            Failed
        )
        ;
        load_files_list(
            Rest,
            Loaded0,
            Loaded,
            Failed1
        ),

        Failed is Failed1 + 1
    ).


% ================================================================
% ACTIVE FILE MANAGEMENT
% ================================================================

% Clear the current selection.
% Other loaded files remain available.

deactivate_file :-
    retractall(active_file(_)),
    retractall(active_module(_)).


% Activate a file that has already been loaded.

activate_file(File0) :-
    normalize_file_name(File0, File),

    (
        loaded_file(File, Module, _)
        ->
        deactivate_file,

        assertz(active_file(File)),
        assertz(active_module(Module)),

        format(
            '[OK] Active file: ~w~n',
            [File]
        )
        ;
        throw(
            error(
                existence_error(loaded_prolog_file, File),
                context(
                    activate_file/1,
                    'The file must be loaded before activation.'
                )
            )
        )
    ).


% ================================================================
% SELECT FILE
% ================================================================

% This is the command sent when the user clicks a file.
%
% If already loaded:
%   Activate it.
%
% If not loaded:
%   Load it, then activate it.
%
% No other file is unloaded or activated.

consult_file(File0) :-
    normalize_file_name(File0, File),

    (
        loaded_file(File, _, _)
        ->
        true
        ;
        load_one_file(File)
    ),

    activate_file(File).


% ================================================================
% RELOAD SELECTED FILE
% ================================================================

reconsult_file(File0) :-
    normalize_file_name(File0, File),

    deactivate_file,

    (
        loaded_file(File, _, _)
        ->
        unload_one_file(File)
        ;
        true
    ),

    load_one_file(File),
    activate_file(File).


% ================================================================
% SWITCH ACTIVE FILE
% ================================================================

% Switches the active module.
% Does not unload the previously selected file.

switch_file(File) :-
    consult_file(File).


% ================================================================
% UNLOAD ONE FILE
% ================================================================

unload_one_file(File0) :-
    normalize_file_name(File0, File),

    (
        retract(
            loaded_file(File, _Module, Path)
        )
        ->
        (
            active_file(File)
            ->
            deactivate_file
            ;
            true
        ),

        catch(
            unload_file(Path),
            Error,
            format(
                '[WARNING] Could not unload source ~w: ~q~n',
                [Path, Error]
            )
        ),

        format(
            '[OK] Unloaded ~w~n',
            [File]
        )
        ;
        format(
            '[INFO] File ~w was not loaded.~n',
            [File]
        )
    ).


% Public helper for unloading a teaching file.

unload_teaching_file(File) :-
    unload_one_file(File).


% ================================================================
% UNLOAD ALL FILES
% ================================================================

unload_all :-
    findall(
        File,
        loaded_file(File, _, _),
        Files
    ),

    forall(
        member(File, Files),
        unload_one_file(File)
    ),

    retractall(loaded_file(_, _, _)),
    deactivate_file,

    (
        Files = []
        ->
        writeln('No files loaded.')
        ;
        length(Files, Count),

        format(
            'Unloaded ~d file(s).~n',
            [Count]
        )
    ).


% ================================================================
% CLEAR DYNAMIC FACTS
% ================================================================

% Only dynamic predicates in the active module are affected.

clear_all_facts :-
    (
        active_module(Module)
        ->
        findall(
            Name/Arity,
            (
                current_predicate(Module:Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(
                    Module:Head,
                    defined
                ),
                predicate_property(
                    Module:Head,
                    dynamic
                )
            ),
            Predicates0
        ),

        sort(Predicates0, Predicates),

        forall(
            member(Name/Arity, Predicates),
            (
                functor(Head, Name, Arity),

                catch(
                    retractall(Module:Head),
                    _,
                    true
                )
            )
        ),

        length(Predicates, Count),

        format(
            'Cleared ~d dynamic predicate(s) in module ~w.~n',
            [Count, Module]
        )
        ;
        writeln('No active file selected.')
    ).


% ================================================================
% LIST LOADED FILES
% ================================================================

list_files :-
    findall(
        File-Module,
        loaded_file(File, Module, _),
        Pairs0
    ),

    sort(Pairs0, Pairs),

    (
        Pairs = []
        ->
        writeln('No files loaded.')
        ;
        length(Pairs, Count),

        format(
            'Loaded files (~d):~n',
            [Count]
        ),

        forall(
            member(File-Module, Pairs),
            (
                (
                    active_file(File)
                    ->
                    Mark = ' [ACTIVE]'
                    ;
                    Mark = ' [inactive]'
                ),

                format(
                    '  - ~w -> ~w~w~n',
                    [File, Module, Mark]
                )
            )
        )
    ).


% ================================================================
% SHOW ACTIVE FILE
% ================================================================

current_file :-
    (
        active_file(File),
        active_module(Module)
        ->
        format(
            'Active file: ~w (module: ~w)~n',
            [File, Module]
        )
        ;
        writeln('No active file.')
    ).


% ================================================================
% LIST PREDICATES IN ACTIVE FILE
% ================================================================

list_predicates :-
    (
        active_module(Module),
        active_file(File)
        ->
        findall(
            Name/Arity,
            (
                current_predicate(Module:Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(
                    Module:Head,
                    defined
                )
            ),
            Predicates0
        ),

        sort(Predicates0, Predicates),

        length(Predicates, Count),

        format(
            'Predicates in ~w (~d):~n',
            [File, Count]
        ),

        forall(
            member(Name/Arity, Predicates),
            format(
                '  ~w/~d~n',
                [Name, Arity]
            )
        )
        ;
        writeln('No active file selected.')
    ).


% ================================================================
% SESSION INFORMATION
% ================================================================

show_thread :-
    thread_self(Thread),

    format(
        'Current Prolog thread: ~w~n',
        [Thread]
    ).


session_info :-
    current_file,
    list_files.


% ================================================================
% HELP
% ================================================================

help :-
    writeln('IDEAS Prolog Runtime Commands:'),
    nl,

    writeln('  help.'),
    writeln('  load_all.'),
    writeln('  consult_file(File).'),
    writeln('  reconsult_file(File).'),
    writeln('  switch_file(File).'),
    writeln('  unload_file(File).'),
    writeln('  unload_all.'),
    writeln('  clear_all_facts.'),
    writeln('  list_files.'),
    writeln('  current_file.'),
    writeln('  list_predicates.'),
    writeln('  list_sessions.'),
    writeln('  session_info.'),

    nl,

    writeln('WORKFLOW:'),
    writeln('  1. Select a domain.'),
    writeln('  2. Load its files using load_all.'),
    writeln('  3. Select a teaching file using consult_file(File).'),
    writeln('  4. Execute queries in the selected file.'),

    nl,

    writeln('IMPORTANT:'),
    writeln('  Every teaching file has its own module.'),
    writeln('  Only one teaching file is active at a time.'),
    writeln('  Switching files does not unload other files.'),
    writeln('  All ordinary queries execute ONLY in the active module.'),
    writeln('  start/0 is also routed to the active module.').


% ================================================================
% INITIALIZATION
% ================================================================

:- initialization(
    (
        retractall(active_sessions(_)),
        retractall(loaded_file(_, _, _)),
        deactivate_file,
        writeln('IDEAS Prolog runtime ready.')
    )
).
