% IDEAS Prolog runtime
% One SWI-Prolog process is started per IDEAS user.
% Each downloaded source file is loaded into its own module.

:- encoding(utf8).
:- use_module(library(lists)).
:- use_module(library(filesex)).

:- dynamic runtime_dir/1.
:- dynamic active_sessions/1.
:- dynamic loaded_file/3.       % FileName, Module, AbsolutePath
:- dynamic active_file/1.
:- dynamic active_module/1.

% ------------------------------------------------------------------
% Command routing
% ------------------------------------------------------------------

% These commands belong to the runtime, not to the currently selected
% teaching file. Keep this list synchronized with the IDEAS UI commands.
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

% Called by the Node.js command wrapper.
% System commands execute in user; ordinary queries execute in the
% module belonging to the currently active teaching file.
execute_query(Goal) :-
    nonvar(Goal),
    functor(Goal, Name, Arity),
    system_command(Name/Arity),
    !,
    dispatch_system(Goal).
execute_query(Goal) :-
    (   active_module(Module)
    ->  call(Module:Goal)
    ;   throw(error(existence_error(active_prolog_module, none),
                    context(execute_query/1,
                            'Select a domain containing a Prolog file first.')))
    ).


% ------------------------------------------------------------------
% API command execution
% ------------------------------------------------------------------

% Executes a command parsed from an atom.
% All internal variables remain local to this predicate.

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

% Interactive execution.
% Variables are local to this predicate, not the SWI-Prolog top level.

api_execute_interactive_atom(Atom) :-
    catch(
        (
            read_term_from_atom(
                Atom,
                Goal,
                [variable_names(_Names)]
            ),
            execute_query(Goal)
        ),
        Error,
        (
            print_message(error, Error),
            writeln('PROLOG_COMMAND_ERROR')
        )
    ).

% ------------------------------------------------------------------
% Session management
% ------------------------------------------------------------------

set_runtime_dir(Dir0) :-
    (   atom(Dir0)
    ->  Dir = Dir0
    ;   string(Dir0)
    ->  atom_string(Dir, Dir0)
    ;   throw(error(type_error(atom, Dir0), _))
    ),
    (   exists_directory(Dir)
    ->  true
    ;   throw(error(existence_error(directory, Dir), _))
    ),
    retractall(runtime_dir(_)),
    assertz(runtime_dir(Dir)),
    format('Runtime directory set: ~w~n', [Dir]).

init_session :-
    init_session(anonymous).

init_session(UserId) :-
    retractall(loaded_file(_, _, _)),
    retractall(active_file(_)),
    retractall(active_module(_)),
    (   active_sessions(Users0)
    ->  (memberchk(UserId, Users0) -> Users = Users0 ; Users = [UserId|Users0])
    ;   Users = [UserId]
    ),
    retractall(active_sessions(_)),
    assertz(active_sessions(Users)),
    format('Session initialized for user: ~w~n', [UserId]).

end_session :-
    unload_all,
    retractall(runtime_dir(_)),
    format('Session ended.~n').

end_session(UserId) :-
    end_session,
    (   active_sessions(Users0)
    ->  delete(Users0, UserId, Users),
        retractall(active_sessions(_)),
        (Users = [] -> true ; assertz(active_sessions(Users)))
    ;   true
    ),
    format('Session ended for user: ~w~n', [UserId]).

list_sessions :-
    (   active_sessions(Users)
    ->  length(Users, Count),
        format('Active sessions (~d): ~w~n', [Count, Users])
    ;   writeln('No active sessions')
    ).

% ------------------------------------------------------------------
% File/module loading
% ------------------------------------------------------------------

valid_pl_name(File) :-
    atom(File),
    file_name_extension(_, pl, File),
    \+ sub_atom(File, _, _, _, '/'),
    \+ sub_atom(File, _, _, _, '\\'),
    File \== '.',
    File \== '..'.

module_for_file(File, Module) :-
    (   loaded_file(File, Existing, _)
    ->  Module = Existing
    ;   % The source filename is unique within one domain folder.
        % Using it in the module atom avoids collisions after unloading.
        format(atom(Module), 'ideas_file_~w', [File])
    ).

resolve_file(File, Path) :-
    (   runtime_dir(Dir)
    ->  true
    ;   throw(error(existence_error(runtime_directory, unset), _))
    ),
    (   atom(File)
    ->  FileAtom = File
    ;   string(File)
    ->  atom_string(FileAtom, File)
    ;   throw(error(type_error(atom, File), _))
    ),
    (   valid_pl_name(FileAtom)
    ->  true
    ;   throw(error(domain_error(prolog_file_name, File), _))
    ),
    directory_file_path(Dir, FileAtom, Path),
    (   exists_file(Path)
    ->  true
    ;   throw(error(existence_error(source_sink, Path), _))
    ).

load_one_file(File) :-
    resolve_file(File, Path),
    (   loaded_file(File, _, _)
    ->  unload_one_file(File)
    ;   true
    ),
    module_for_file(File, Module),
    catch(
        load_files(Path, [module(Module), if(true)]),
        Error,
        (format('[ERROR] Could not load ~w: ~q~n', [File, Error]), throw(Error))
    ),
    assertz(loaded_file(File, Module, Path)),
    retractall(active_file(_)),
    retractall(active_module(_)),
    assertz(active_file(File)),
    assertz(active_module(Module)),
    format('[OK] Loaded ~w into module ~w~n', [File, Module]).

load_all :-
    (   runtime_dir(Dir)
    ->  true
    ;   throw(error(existence_error(runtime_directory, unset), _))
    ),
    directory_files(Dir, Entries),
    include(pl_entry, Entries, Files0),
    sort(Files0, Files),
    (   Files = []
    ->  writeln('No .pl files found in the selected domain.')
    ;   unload_all,
        load_files_list(Files, 0, Loaded, Failed),
        format('Load summary: ~d loaded, ~d failed.~n', [Loaded, Failed]),
        (Failed =:= 0 -> true ; throw(error(domain_error(all_files_loaded, Failed), _)))
    ).

pl_entry(File) :-
    atom(File),
    file_name_extension(_, pl, File).

load_files_list([], Loaded, Loaded, 0).
load_files_list([File|Rest], Loaded0, Loaded, Failed) :-
    (   catch(load_one_file(File), Error,
              (format('[ERROR] ~w~n', [Error]), fail))
    ->  Loaded1 is Loaded0 + 1,
        load_files_list(Rest, Loaded1, Loaded, Failed)
    ;   load_files_list(Rest, Loaded0, Loaded, Failed1),
        Failed is Failed1 + 1
    ).

consult_file(File) :-
    load_one_file(File).

reconsult_file(File) :-
    (loaded_file(File, _, _) -> unload_one_file(File) ; true),
    load_one_file(File).

switch_file(File) :-
    consult_file(File).

unload_one_file(File) :-
    (   retract(loaded_file(File, _Module, Path))
    ->  catch(unload_file(Path), _, true),
        (   active_file(File)
        ->  retractall(active_file(_)),
            retractall(active_module(_)),
            (   loaded_file(Other, OtherModule, _)
            ->  assertz(active_file(Other)),
                assertz(active_module(OtherModule))
            ;   true
            )
        ;   true
        ),
        format('[OK] Unloaded ~w~n', [File])
    ;   true
    ).

% Do not redefine SWI-Prolog's built-in unload_file/1.
% The public IDEAS command is dispatched through this helper instead.
unload_teaching_file(File) :-
    unload_one_file(File).

dispatch_system(unload_file(File)) :-
    !,
    unload_teaching_file(File).
dispatch_system(Goal) :-
    call(user:Goal).

unload_all :-
    findall(File, loaded_file(File, _, _), Files),
    forall(member(File, Files), unload_one_file(File)),
    retractall(loaded_file(_, _, _)),
    retractall(active_file(_)),
    retractall(active_module(_)),
    (Files = [] -> writeln('No files loaded.') ;
     length(Files, Count), format('Unloaded ~d file(s).~n', [Count])).

% ------------------------------------------------------------------
% Knowledge base operations
% ------------------------------------------------------------------

clear_all_facts :-
    (   active_module(Module)
    ->  findall(Name/Arity,
                ( current_predicate(Module:Name/Arity),
                  functor(Head, Name, Arity),
                  predicate_property(Module:Head, dynamic)
                ),
                Predicates0),
        sort(Predicates0, Predicates),
        forall(member(Name/Arity, Predicates),
               (functor(Head, Name, Arity), catch(retractall(Module:Head), _, true))),
        length(Predicates, Count),
        format('Cleared dynamic predicates (~d) in module ~w.~n',
               [Count, Module])
    ;   writeln('No active file selected.')
    ).

% ------------------------------------------------------------------
% Information and help
% ------------------------------------------------------------------

list_files :-
    findall(File-Module, loaded_file(File, Module, _), Pairs),
    (   Pairs = []
    ->  writeln('No files loaded.')
    ;   length(Pairs, Count),
        format('Loaded files (~d):~n', [Count]),
        forall(member(File-Module, Pairs),
               ( (active_file(File) -> Mark = ' [active]' ; Mark = ''),
                 format('  - ~w -> ~w~w~n', [File, Module, Mark])
               ))
    ).

current_file :-
    (   active_file(File), active_module(Module)
    ->  format('Active file: ~w (module ~w)~n', [File, Module])
    ;   writeln('No active file.')
    ).

list_predicates :-
    (   active_module(Module), active_file(File)
    ->  findall(Name/Arity,
                ( current_predicate(Module:Name/Arity),
                  functor(Head, Name, Arity),
                  predicate_property(Module:Head, defined)
                ),
                Predicates0),
        sort(Predicates0, Predicates),
        length(Predicates, Count),
        format('Predicates in ~w (~d):~n', [File, Count]),
        forall(member(Name/Arity, Predicates),
               format('  ~w/~d~n', [Name, Arity]))
    ;   writeln('No active file selected.')
    ).

show_thread :-
    thread_self(Thread),
    format('Current Prolog thread: ~w~n', [Thread]).

session_info :-
    current_file,
    list_files.

help :-
    writeln('IDEAS Prolog commands:'),
    writeln('  help.'),
    writeln('  load_all.'),
    writeln('  consult_file(File).'),
    writeln('  reconsult_file(File).'),
    writeln('  unload_file(File).'),
    writeln('  unload_all.'),
    writeln('  clear_all_facts.'),
    writeln('  list_files.'),
    writeln('  current_file.'),
    writeln('  list_predicates.'),
    writeln('  list_sessions.'),
    writeln('Ordinary queries run in the currently active file module.').

:- initialization((retractall(active_sessions(_)), writeln('IDEAS Prolog runtime ready.'))).
