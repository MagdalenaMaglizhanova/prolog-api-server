
:- encoding(utf8).

:- use_module(library(lists)).
:- use_module(library(filesex)).

:- dynamic runtime_dir/1.
:- dynamic knowledge_dir/1.
:- dynamic student_dir/1.
:- dynamic current_user/1.
:- dynamic loaded_file/1.
:- dynamic active_file/2.

% =========================================================
% INITIALIZATION
% =========================================================

:- initialization(init).

init :-
    retractall(runtime_dir(_)),
    retractall(knowledge_dir(_)),
    retractall(student_dir(_)),
    retractall(current_user(_)),
    retractall(loaded_file(_)),
    retractall(active_file(_, _)),
    writeln('Prolog isolated workspace initialized.').


% =========================================================
% SESSION MANAGEMENT
% =========================================================

init_session :-
    init_session(anonymous).

init_session(UserId) :-
    retractall(current_user(_)),
    assertz(current_user(UserId)),
    retractall(loaded_file(_)),
    retractall(active_file(_, _)),
    format('Session initialized for user: ~w~n', [UserId]).

end_session :-
    unload_all,
    retractall(current_user(_)),
    writeln('Session ended.').

end_session(UserId) :-
    (   current_user(UserId)
    ->  end_session
    ;   format('No active session for user: ~w~n', [UserId])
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
    !,
    % При смяна на домейн първо разтоварваме старите файлове.
    unload_all,

    retractall(runtime_dir(_)),
    retractall(knowledge_dir(_)),
    retractall(student_dir(_)),

    directory_file_path(Dir, 'knowledge', KnowledgeDir),

    (   current_user(UserId)
    ->  atom_concat('students/', UserId, StudentRelativePath),
        directory_file_path(Dir, StudentRelativePath, StudentDir)
    ;   directory_file_path(Dir, 'students', StudentDir)
    ),

    assertz(runtime_dir(Dir)),
    assertz(knowledge_dir(KnowledgeDir)),
    assertz(student_dir(StudentDir)),

    format('Runtime directory: ~w~n', [Dir]),
    format('Knowledge directory: ~w~n', [KnowledgeDir]),
    format('Student directory: ~w~n', [StudentDir]).

set_runtime_dir(_) :-
    writeln('[ERROR] Invalid runtime directory.').


% =========================================================
% HELP
% =========================================================

help :-
    writeln('========================================'),
    writeln('PROLOG SYSTEM COMMANDS'),
    writeln('========================================'),
    writeln('DOMAIN KNOWLEDGE:'),
    writeln('  load_all.                  - Load shared domain files'),
    writeln(''),
    writeln('STUDENT FILES:'),
    writeln('  consult_file(File).        - Load a file'),
    writeln('  reconsult_file(File).      - Reload a file'),
    writeln('  unload_file(File).         - Unload a file'),
    writeln('  unload_all.                - Unload all loaded files'),
    writeln('  switch_file(File).         - Switch active file'),
    writeln(''),
    writeln('KNOWLEDGE MANAGEMENT:'),
    writeln('  clear_all_facts.           - Clear dynamic facts in active file'),
    writeln(''),
    writeln('INFORMATION:'),
    writeln('  list_files.                - List loaded files'),
    writeln('  current_file.              - Show active file'),
    writeln('  list_predicates.           - List predicates in active file'),
    writeln('  list_sessions.             - Show current session'),
    writeln(''),
    writeln('SESSION:'),
    writeln('  init_session(UserId).      - Initialize session'),
    writeln('  end_session.               - End session'),
    writeln(''),
    writeln('EXECUTION:'),
    writeln('  fly(X).                    - Execute a Prolog query'),
    writeln('  Use ; to request another solution'),
    writeln('========================================').


% =========================================================
% FILE UTILITIES
% =========================================================

valid_pl_filename(File) :-
    atom(File),
    file_base_name(File, File),
    file_name_extension(_, pl, File).

find_pl_files(Directory, Files) :-
    (   exists_directory(Directory)
    ->  directory_files(Directory, AllFiles),
        include(valid_pl_filename, AllFiles, Files0),
        sort(Files0, Files)
    ;   Files = []
    ).

find_file_path(File, Path) :-
    valid_pl_filename(File),
    (
        student_dir(StudentDir),
        directory_file_path(StudentDir, File, StudentPath),
        exists_file(StudentPath)
    ->
        Path = StudentPath
    ;
        knowledge_dir(KnowledgeDir),
        directory_file_path(KnowledgeDir, File, KnowledgePath),
        exists_file(KnowledgePath)
    ).


% =========================================================
% LOAD SHARED DOMAIN KNOWLEDGE
% =========================================================

% Зареждат се само файловете от knowledge/.
% Ученическите програми не се зареждат от тази команда.

load_all :-
    (   knowledge_dir(Dir)
    ->  true
    ;   writeln('[ERROR] Domain directory is not configured.'),
        !
    ),

    (   exists_directory(Dir)
    ->  find_pl_files(Dir, Files),
        length(Files, Total),
        format('Loading ~d shared domain file(s)...~n', [Total]),
        load_domain_files(Files, Loaded, Failed),
        length(Loaded, LoadedCount),
        length(Failed, FailedCount),
        format('Loaded: ~d/~d~n', [LoadedCount, Total]),
        (   FailedCount > 0
        ->  format('Failed: ~d file(s)~n', [FailedCount])
        ;   true
        )
    ;   format('[ERROR] Knowledge directory not found: ~w~n', [Dir])
    ).

load_domain_files([], [], []).

load_domain_files([File|Rest], Loaded, Failed) :-
    knowledge_dir(Dir),
    directory_file_path(Dir, File, Path),

    (   load_prolog_file(Path)
    ->  Loaded = [File|LoadedRest],
        Failed = FailedRest
    ;   Loaded = LoadedRest,
        Failed = [File|FailedRest]
    ),

    load_domain_files(Rest, LoadedRest, FailedRest).


% =========================================================
% LOAD A PROLOG FILE
% =========================================================

load_prolog_file(Path) :-
    (   loaded_file(Path)
    ->  format('[INFO] Already loaded: ~w~n', [Path])
    ;   catch(
            load_files(Path, [if(true)]),
            Error,
            (
                format('[ERROR] Loading ~w: ~w~n', [Path, Error]),
                fail
            )
        ),
        assertz(loaded_file(Path)),
        file_base_name(Path, File),
        retractall(active_file(_, _)),
        assertz(active_file(File, Path)),
        format('[OK] Loaded: ~w~n', [File])
    ).


% =========================================================
% CONSULT FILE
% =========================================================

% Търси първо в директорията на текущия ученик,
% след това в общите знания на домейна.

consult_file(File) :-
    (   find_file_path(File, Path)
    ->  load_prolog_file(Path)
    ;   format('[ERROR] File not found: ~w~n', [File]),
        fail
    ).

consult_file(File, UserId) :-
    (   current_user(UserId)
    ->  consult_file(File)
    ;   format('[ERROR] Session does not belong to user: ~w~n', [UserId]),
        fail
    ).


% =========================================================
% RECONSULT FILE
% =========================================================

reconsult_file(File) :-
    (   find_file_path(File, Path)
    ->  (
            loaded_file(Path)
        ->
            catch(
                system:unload_file(Path),
                Error,
                format('[WARNING] Unload warning: ~w~n', [Error])
            ),
            retractall(loaded_file(Path))
        ;
            true
        ),

        load_prolog_file(Path),
        format('[OK] File reloaded: ~w~n', [File])
    ;
        format('[ERROR] File not found: ~w~n', [File]),
        fail
    ).

reconsult_file(File, UserId) :-
    (   current_user(UserId)
    ->  reconsult_file(File)
    ;   format('[ERROR] Session does not belong to user: ~w~n', [UserId]),
        fail
    ).


% =========================================================
% UNLOAD FILES
% =========================================================

unload_file(File) :-
    (   loaded_file(Path),
        file_base_name(Path, File)
    ->  catch(
            system:unload_file(Path),
            Error,
            format('[WARNING] Unload warning: ~w~n', [Error])
        ),

        retractall(loaded_file(Path)),
        retractall(active_file(File, Path)),
        format('[OK] Unloaded: ~w~n', [File])
    ;
        format('[INFO] File is not loaded: ~w~n', [File])
    ).

unload_all :-
    findall(Path, loaded_file(Path), Files),

    forall(
        member(Path, Files),
        (
            catch(
                system:unload_file(Path),
                Error,
                format('[WARNING] Could not unload ~w: ~w~n',
                       [Path, Error])
            )
        )
    ),

    retractall(loaded_file(_)),
    retractall(active_file(_, _)),

    length(Files, Count),
    format('Unloaded ~d file(s).~n', [Count]).


% =========================================================
% SWITCH ACTIVE FILE
% =========================================================

switch_file(NewFile) :-
    (   active_file(CurrentFile, _)
    ->  format('Switching from ~w to ~w~n', [CurrentFile, NewFile])
    ;   true
    ),
    consult_file(NewFile).


% =========================================================
% CLEAR DYNAMIC FACTS
% =========================================================

clear_all_facts :-
    (   active_file(File, Path)
    ->  findall(
            Name/Arity,
            (
                current_predicate(Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(Head, dynamic),
                predicate_property(Head, file(Path))
            ),
            Predicates0
        ),

        sort(Predicates0, Predicates),

        (   Predicates = []
        ->  format('No dynamic predicates found in ~w~n', [File])
        ;   forall(
                member(Name/Arity, Predicates),
                (
                    functor(Head, Name, Arity),
                    retractall(Head)
                )
            ),
            length(Predicates, Count),
            format('Cleared ~d dynamic predicate(s) in ~w~n',
                   [Count, File])
        )
    ;
        writeln('[INFO] No active file selected.')
    ).


% =========================================================
% LIST LOADED FILES
% =========================================================

list_files :-
    findall(File, loaded_file_with_name(File), Files),

    (   Files = []
    ->  writeln('No files loaded.')
    ;   length(Files, Count),
        format('Loaded files (~d):~n', [Count]),
        forall(
            member(File, Files),
            format('  - ~w~n', [File])
        )
    ).

loaded_file_with_name(File) :-
    loaded_file(Path),
    file_base_name(Path, File).


% =========================================================
% CURRENT FILE
% =========================================================

current_file :-
    (   active_file(File, _)
    ->  format('Active file: ~w~n', [File])
    ;   writeln('No active file.')
    ).


% =========================================================
% LIST PREDICATES IN ACTIVE FILE
% =========================================================

list_predicates :-
    (   active_file(File, Path)
    ->  findall(
            Name/Arity,
            (
                current_predicate(Name/Arity),
                functor(Head, Name, Arity),
                predicate_property(Head, file(Path))
            ),
            Predicates0
        ),

        sort(Predicates0, Predicates),

        (   Predicates = []
        ->  format('No predicates found in ~w~n', [File])
        ;   length(Predicates, Count),
            format('Predicates in ~w (~d):~n', [File, Count]),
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
    ->  format('Current user: ~w~n', [UserId]),
        (   runtime_dir(Dir)
        ->  format('Current domain directory: ~w~n', [Dir])
        ;   writeln('No domain selected.')
        ),
        list_files
    ;
        writeln('No active session.')
    ).

show_thread :-
    thread_self(ThreadId),
    format('Current thread: ~w~n', [ThreadId]).


% =========================================================
% EXECUTE COMMAND IN USER CONTEXT
% =========================================================

with_user(UserId, Command) :-
    (   current_user(UserId)
    ->  catch(
            call(Command),
            Error,
            format('[ERROR] ~w~n', [Error])
        )
    ;
        format('[ERROR] No active session for user: ~w~n', [UserId])
    ).
