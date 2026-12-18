
% ================================================================
% IDEAS Prolog Runtime
%
% One SWI-Prolog process per IDEAS user.
% Each downloaded source file is loaded into its own module.
%
% All files remain loaded and available.
% Only one teaching file is active at a time.
% Ordinary queries are executed ONLY in the active module.
% ================================================================

:- encoding(utf8).

:- use_module(library(lists)).
:- use_module(library(filesex)).

:- dynamic runtime_dir/1.
:- dynamic active_sessions/1.
:- dynamic loaded_file/3.       % FileName, Module, AbsolutePath
:- dynamic active_file/1.
:- dynamic active_module/1.


% ================================================================
% COMMAND ROUTING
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


% System commands execute in the runtime.
% Ordinary queries execute ONLY in the active teaching module.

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
% API COMMAND EXECUTION
% ================================================================

% Executes a command received from Node.js.
% Variables remain local to the current command.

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


% System commands return a single result.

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


% Ordinary queries execute in the active module only.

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
% Preserves interactive predicates such as start/0.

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
        throw(error(existence_error(directory, Dir), _))
    ),
    retractall(runtime_dir(_)),
    assertz(runtime_dir(Dir)),
    format('Runtime directory set: ~w~n', [Dir]).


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
        throw(error(type_error(atom, Value), _))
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
    format('Session initialized for user: ~w~n', [UserId]).


end_session :-
    unload_all,
    retractall(runtime_dir(_)),
    retractall(active_sessions(_)),
    format('Session ended.~n').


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
    format('Session ended for user: ~w~n', [UserId]).


list_sessions :-
    (
        active_sessions(Users)
        ->
        length(Users, Count),
        format('Active sessions (~d): ~w~n', [Count, Users])
        ;
        writeln('No active sessions.')
    ).


% ================================================================
% FILE AND MODULE MANAGEMENT
% ================================================================

% Normalize a filename received as an atom or string.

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
        throw(error(type_error(atom, File0), _))
    ),
    (
        valid_pl_name(File)
        ->
        true
        ;
        throw(error(domain_error(prolog_file_name, File0), _))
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


% Every file receives a stable, separate module.
% The hash is deterministic for the same filename.

module_for_file(File0, Module) :-
    normalize_file_name(File0, File),
    term_hash(File, Hash),
    format(atom(Module), 'ideas_file_~d', [Hash]).


% Resolve a filename inside the current runtime directory.

resolve_file(File0, File, Path) :-
    normalize_file_name(File0, File),
    (
        runtime_dir(Dir)
        ->
        true
        ;
        throw(error(existence_error(runtime_directory, unset), _))
    ),
    directory_file_path(Dir, File, Path),
    (
        exists_file(Path)
        ->
        true
        ;
        throw(error(existence_error(source_sink, Path), _))
    ).


% ------------------------------------------------
% Load one file WITHOUT activating it.
% ------------------------------------------------

load_one_file(File0) :-
    resolve_file(File0, File, Path),

    % Remove the old version if already loaded.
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
            % Attempt cleanup if loading was only partially successful.
            catch(unload_file(Path), _, true),
            format(
                '[ERROR] Could not load ~w: ~q~n',
                [File, Error]
            ),
            throw(Error)
        )
    ),

    assertz(loaded_file(File, Module, Path)),

    format(
        '[OK] Loaded ~w into module ~w~n',
        [File, Module]
    ).


% ------------------------------------------------
% Load all files in the selected domain.
%
% IMPORTANT:
% Loading files does NOT activate any file.
% ------------------------------------------------

load_all :-
    (
        runtime_dir(Dir)
        ->
        true
        ;
        throw(error(existence_error(runtime_directory, unset), _))
    ),

    directory_files(Dir, Entries),
    include(pl_entry, Entries, Files0),
    sort(Files0, Files),

    % Remove previously loaded files first.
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

        % No file is active after load_all.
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
                    context(load_all/0, 'Some teaching files could not be loaded.')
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
                format('[ERROR] ~w: ~q~n', [File, Error]),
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

% Remove the current active selection.
% Loaded files remain loaded.

deactivate_file :-
    retractall(active_file(_)),
    retractall(active_module(_)).


% Activate a file that is already loaded.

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


% ------------------------------------------------
% consult_file/1
%
% Loads the file if necessary.
% Activates only the selected file.
% All other files remain loaded but inactive.
% ------------------------------------------------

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


% ------------------------------------------------
% reconsult_file/1
%
% Reloads and activates only the selected file.
% ------------------------------------------------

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


% ------------------------------------------------
% switch_file/1
%
% Changes the active file without unloading others.
% ------------------------------------------------

switch_file(File) :-
    consult_file(File).


% ================================================================
% FILE UNLOADING
% ================================================================

% Unload a file.
% If it was active, no other file is activated automatically.

unload_one_file(File0) :-
    normalize_file_name(File0, File),
    (
        retract(loaded_file(File, _Module, Path))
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


% Do not redefine SWI-Prolog's built-in unload_file/1.
% The public IDEAS command is dispatched through this helper.

unload_teaching_file(File) :-
    unload_one_file(File).


% Runtime system command dispatcher.

dispatch_system(unload_file(File)) :-
    !,
    unload_teaching_file(File).

dispatch_system(Goal) :-
    call(user:Goal).


% ------------------------------------------------
% Unload all teaching files.
% ------------------------------------------------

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
% KNOWLEDGE BASE OPERATIONS
% ================================================================

% Clear dynamic predicates only in the active module.
% Static predicates and predicates in other modules remain untouched.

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
            'Cleared dynamic predicates (~d) in module ~w.~n',
            [Count, Module]
        )
        ;
        writeln('No active file selected.')
    ).


% ================================================================
% INFORMATION COMMANDS
% ================================================================

% List every loaded file.
% Mark only the currently active file.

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


% Show the currently active file.

current_file :-
    (
        active_file(File),
        active_module(Module)
        ->
        format(
            'Active file: ~w (module ~w)~n',
            [File, Module]
        )
        ;
        writeln('No active file.')
    ).


% List predicates belonging only to the active file.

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
    writeln(''),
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
    writeln(''),
    writeln('IMPORTANT:'),
    writeln('  load_all loads all files but activates none.'),
    writeln('  consult_file(File) activates only the selected file.'),
    writeln('  Other files remain loaded but inactive.'),
    writeln('  Ordinary queries execute only in the active module.'),
    writeln('  Each teaching file has its own start/0 predicate.').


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
