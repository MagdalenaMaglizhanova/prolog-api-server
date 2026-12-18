
% ================================================================
% IDEAS Prolog Runtime
%
% One SWI-Prolog process per IDEAS user.
% Each downloaded source file is loaded into its own module.
%
% All files are loaded independently.
% Loading all files DOES NOT select an active file.
% Selecting a file activates its module.
% Ordinary queries execute ONLY in the active teaching module.
% Interactive programs can read input from Node.js process stdin.
% ================================================================

:- encoding(utf8).

:- use_module(library(lists)).
:- use_module(library(filesex)).

:- dynamic runtime_dir/1.
:- dynamic active_sessions/1.
:- dynamic loaded_file/3.       % FileName, Module, AbsolutePath
:- dynamic active_file/1.
:- dynamic active_module/1.

% ----------------------------------------------------------------
% OUTPUT CONFIGURATION
% ----------------------------------------------------------------

configure_output :-
    catch(set_stream(user_output, buffer(false)), _, true),
    catch(set_stream(user_error, buffer(false)), _, true),
    flush_output.

% ----------------------------------------------------------------
% COMMAND ROUTING
% ----------------------------------------------------------------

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
system_command(debug_module/0).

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
                    'Select a domain containing a Prolog file first.'
                )
            )
        )
    ).

% ----------------------------------------------------------------
% NORMAL API COMMAND EXECUTION
% ----------------------------------------------------------------

api_execute_atom(Atom) :-
    configure_output,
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
    ),
    flush_output.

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

% ----------------------------------------------------------------
% INTERACTIVE API COMMAND EXECUTION
% ----------------------------------------------------------------

api_execute_interactive_atom(Atom) :-
    configure_output,
    catch(
        (
            read_term_from_atom(
                Atom,
                Goal,
                [variable_names(_Names)]
            ),
            run_interactive_goal(Goal)
        ),
        Error,
        (
            print_message(error, Error),
            writeln('PROLOG_COMMAND_ERROR')
        )
    ),
    flush_output.

run_interactive_goal(Goal) :-
    current_input(PreviousInput),
    current_output(PreviousOutput),
    setup_call_cleanup(
        (
            set_input(user_input),
            set_output(user_output)
        ),
        (
            active_module(Module)
        ->
            call(Module:Goal)
        ;
            throw(
                error(
                    existence_error(active_prolog_module, none),
                    context(
                        run_interactive_goal/1,
                        'No active teaching module. Select a file first.'
                    )
                )
            )
        ),
        (
            set_input(PreviousInput),
            set_output(PreviousOutput),
            flush_output
        )
    ).

% ----------------------------------------------------------------
% SESSION MANAGEMENT
% ----------------------------------------------------------------

set_runtime_dir(Dir0) :-
    (
        atom(Dir0)
    ->
        Dir = Dir0
    ;
        string(Dir0)
    ->
        atom_string(Dir, Dir0)
    ;
        throw(error(type_error(atom, Dir0), _))
    ),
    (
        exists_directory(Dir)
    ->
        true
    ;
        throw(error(existence_error(directory, Dir), _))
    ),
    retractall(runtime_dir(_)),
    assertz(runtime_dir(Dir)),
    format('Runtime directory set: ~w~n', [Dir]),
    flush_output.

init_session :-
    init_session(anonymous).

init_session(UserId) :-
    retractall(loaded_file(_, _, _)),
    retractall(active_file(_)),
    retractall(active_module(_)),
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
    format('Session initialized for user: ~w~n', [UserId]),
    flush_output.

end_session :-
    unload_all,
    retractall(runtime_dir(_)),
    format('Session ended.~n'),
    flush_output.

end_session(UserId) :-
    end_session,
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
    format('Session ended for user: ~w~n', [UserId]),
    flush_output.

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
        writeln('No active sessions')
    ),
    flush_output.

% ----------------------------------------------------------------
% FILE AND MODULE MANAGEMENT
% ----------------------------------------------------------------

valid_pl_name(File) :-
    atom(File),
    file_name_extension(_, pl, File),
    \+ sub_atom(File, _, _, _, '/'),
    \+ sub_atom(File, _, _, _, '\\'),
    File \== '.',
    File \== '..'.

module_for_file(File, Module) :-
    (
        loaded_file(File, Existing, _)
    ->
        Module = Existing
    ;
        (
            atom(File),
            file_name_extension(Base, pl, File)
        ->
            format(atom(Module), 'ideas_file_~w', [Base])
        ;
            format(atom(Module), 'ideas_file_~w', [File])
        )
    ).

resolve_file(File, Path) :-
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
    (
        atom(File)
    ->
        FileAtom = File
    ;
        string(File)
    ->
        atom_string(FileAtom, File)
    ;
        throw(error(type_error(atom, File), _))
    ),
    (
        valid_pl_name(FileAtom)
    ->
        true
    ;
        throw(error(domain_error(prolog_file_name, File), _))
    ),
    directory_file_path(Dir, FileAtom, Path),
    (
        exists_file(Path)
    ->
        true
    ;
        throw(error(existence_error(source_sink, Path), _))
    ).

% ----------------------------------------------------------------
% ACTIVATE FILE
%
% Selects an already loaded file.
% Does NOT reload its source code.
% ----------------------------------------------------------------

activate_file(File) :-
    (
        loaded_file(File, Module, _)
    ->
        retractall(active_file(_)),
        retractall(active_module(_)),
        assertz(active_file(File)),
        assertz(active_module(Module)),
        format(
            '[OK] Active file: ~w (module ~w)~n',
            [File, Module]
        )
    ;
        throw(
            error(
                existence_error(loaded_prolog_file, File),
                context(
                    activate_file/1,
                    'The requested file is not loaded.'
                )
            )
        )
    ),
    flush_output.

% ----------------------------------------------------------------
% LOAD ONE FILE
%
% Activate = true:
%   Load and activate the file.
%
% Activate = false:
%   Load the file without changing the active module.
% ----------------------------------------------------------------

load_one_file(File) :-
    load_one_file(File, true).

load_one_file(File, Activate) :-
    resolve_file(File, Path),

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
            format(
                '[ERROR] Could not load ~w: ~q~n',
                [File, Error]
            ),
            throw(Error)
        )
    ),

    assertz(loaded_file(File, Module, Path)),

    (
        Activate == true
    ->
        retractall(active_file(_)),
        retractall(active_module(_)),
        assertz(active_file(File)),
        assertz(active_module(Module)),
        format(
            '[OK] Loaded and activated ~w in module ~w~n',
            [File, Module]
        )
    ;
        format(
            '[OK] Loaded ~w into module ~w~n',
            [File, Module]
        )
    ),

    flush_output.

% ----------------------------------------------------------------
% LOAD ALL FILES
%
% Loads every .pl file into its own module.
% Does NOT select an active file.
% ----------------------------------------------------------------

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

    % Remove previous files and active selection.
    unload_all,

    (
        Files = []
    ->
        writeln('No .pl files found in the selected domain.')
    ;
        load_files_list(Files, 0, Loaded, Failed),

        format(
            'Load summary: ~d loaded, ~d failed.~n',
            [Loaded, Failed]
        ),

        (
            Failed =:= 0
        ->
            writeln('All files are available for selection.')
        ;
            throw(
                error(
                    domain_error(all_files_loaded, Failed),
                    _
                )
            )
        )
    ),

    % Important: no file is active after load_all.
    retractall(active_file(_)),
    retractall(active_module(_)),

    writeln('No active file selected. Choose a file to activate it.'),

    flush_output.

pl_entry(File) :-
    atom(File),
    file_name_extension(_, pl, File).

load_files_list([], Loaded, Loaded, 0).

load_files_list(
    [File|Rest],
    Loaded0,
    Loaded,
    Failed
) :-
    (
        catch(
            load_one_file(File, false),
            Error,
            (
                format('[ERROR] ~w~n', [Error]),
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

% ----------------------------------------------------------------
% PUBLIC FILE COMMANDS
% ----------------------------------------------------------------

% Select an already loaded file.
% If it is not loaded yet, load it and activate it.

consult_file(File) :-
    (
        loaded_file(File, _, _)
    ->
        activate_file(File)
    ;
        load_one_file(File, true)
    ).

% Reload a specific file and make it active.

reconsult_file(File) :-
    (
        loaded_file(File, _, _)
    ->
        unload_one_file(File)
    ;
        true
    ),
    load_one_file(File, true).

% Switch to an already loaded file without reloading.

switch_file(File) :-
    activate_file(File).

% ----------------------------------------------------------------
% UNLOAD ONE FILE
% ----------------------------------------------------------------

unload_one_file(File) :-
    (
        retract(loaded_file(File, _Module, Path))
    ->
        catch(unload_file(Path), _, true),

        (
            active_file(File)
        ->
            retractall(active_file(_)),
            retractall(active_module(_)),

            (
                loaded_file(Other, OtherModule, _)
            ->
                assertz(active_file(Other)),
                assertz(active_module(OtherModule))
            ;
                true
            )
        ;
            true
        ),

        format('[OK] Unloaded ~w~n', [File])
    ;
        true
    ),
    flush_output.

unload_teaching_file(File) :-
    unload_one_file(File).

dispatch_system(unload_file(File)) :-
    !,
    unload_teaching_file(File).

dispatch_system(Goal) :-
    call(user:Goal).

% ----------------------------------------------------------------
% UNLOAD ALL FILES
% ----------------------------------------------------------------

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
    retractall(active_file(_)),
    retractall(active_module(_)),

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
    ),

    flush_output.

% ----------------------------------------------------------------
% KNOWLEDGE BASE OPERATIONS
% ----------------------------------------------------------------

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
    ),

    flush_output.

% ----------------------------------------------------------------
% INFORMATION COMMANDS
% ----------------------------------------------------------------

list_files :-
    findall(
        File-Module,
        loaded_file(File, Module, _),
        Pairs
    ),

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
                    Mark = ' [active]'
                ;
                    Mark = ''
                ),

                format(
                    '  - ~w -> ~w~w~n',
                    [File, Module, Mark]
                )
            )
        )
    ),

    flush_output.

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
    ),

    flush_output.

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
    ),

    flush_output.

debug_module :-
    (
        active_module(M)
    ->
        format('Active module: ~w~n', [M])
    ;
        writeln('No active module')
    ),

    (
        active_file(F)
    ->
        format('Active file: ~w~n', [F])
    ;
        writeln('No active file')
    ),

    findall(
        File-Mod,
        loaded_file(File, Mod, _),
        All
    ),

    format('All loaded: ~w~n', [All]),

    flush_output.

show_thread :-
    thread_self(Thread),
    format(
        'Current Prolog thread: ~w~n',
        [Thread]
    ),
    flush_output.

session_info :-
    current_file,
    list_files.

% ----------------------------------------------------------------
% HELP
% ----------------------------------------------------------------

help :-
    writeln('IDEAS Prolog commands:'),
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
    writeln('  debug_module.'),
    nl,
    writeln('load_all loads all files without selecting one.'),
    writeln('consult_file(File) activates the selected file.'),
    writeln('reconsult_file(File) reloads and activates the file.'),
    writeln('Interactive start runs in the active file module.'),
    flush_output.

% ----------------------------------------------------------------
% INITIALIZATION
% ----------------------------------------------------------------

:- initialization(
    (
        configure_output,
        retractall(active_sessions(_)),
        writeln('IDEAS Prolog runtime ready.'),
        flush_output
    )
).
