:- dynamic registro/4.  % Dynamic es pa modificar los datos de university.txt mientras se ejecuta
:- initialization(main, main). 
main(_Args) :-
    write('\e[34m'),
    writeln('- Registro de ingresos y salidas de la U -'),
    cargar_datos,
    menu.

cargar_datos :-
    retractall(registro(_,_,_,_)),
    open('Proyecto/University.txt', read, S), %Stream
    leer_registros(S),
    close(S).

leer_registros(S) :-
    read(S, X),
    ( X == end_of_file ->
        true
    ;
        assertz(X),
        leer_registros(S)
    ).

menu :- %Mostrar opciones
    nl,
    write('\e[32m'),
    writeln('1. Registrar ingreso'),
    write('\e[31m'),
    writeln('2. Registrar salida'),
    write('\e[0m'),
    writeln('3. Buscar estudiante'),
    writeln('4. Listar'),
    writeln('5. Salir'),
    read(Opcion),
    ejecutar(Opcion).

%ejecutar acciones
ejecutar(1) :- checkin, menu.
ejecutar(2) :- checkout, menu.
ejecutar(3) :- buscar, menu.
ejecutar(4) :- listar, menu.
ejecutar(5) :- writeln('Chao :(').
ejecutar(_) :- writeln('Opcion invalida'), menu.

% Listar todos los registros
listar :-
    registro(ID, Estado, E, S),
    minutos_a_hhmm(E, EHHMM),
    minutos_a_hhmm(S, SHHMM),
    write(ID), write(' - '),
    write(Estado), write(' - '),
    write(EHHMM), write(' - '),
    writeln(SHHMM),
    fail.
listar.

buscar :-
    write('Ingrese ID: '),
    read(ID),
    ( registro(ID, Estado, E, S) ->
        minutos_a_hhmm(E, EHHMM),
        minutos_a_hhmm(S, SHHMM),
        write('Encontrado: '), nl,
        write(ID), write(' '),
        write(Estado), write(' '),
        write(EHHMM), write(' '),
        writeln(SHHMM)
    ;
        writeln('No existe')
    ).

% Registrar ingreso (HHMM) con validación de ID

checkin :-
    write('ID: '),
    read(ID),
    ( registro(ID, _, _, _) ->
        write('Hora entrada (HHMM, ejemplo 0830): '),
        read(HoraNum),
        hhmm_to_minutos(HoraNum, HoraMin),
        ( retract(registro(ID, _, _, _)) -> true ; true ),
        assertz(registro(ID, dentro, HoraMin, 0)),
        guardar
    ;
        writeln('No es de la U')  % ID no válido
    ).
% Registrar salida (HHMM) con validación de ID
checkout :-
    write('ID: '),
    read(ID),
    ( registro(ID, dentro, Entrada, _) ->
        write('Hora salida (HHMM, ejemplo 1445): '),
        read(HoraNum),
        hhmm_to_minutos(HoraNum, SalidaMin),
        assertz(registro(ID, fuera, Entrada, SalidaMin)),
        calcular_tiempo(Entrada, SalidaMin),
        guardar
    ;
        ( registro(ID, _, _, _) ->
            writeln('No tiene registro de entrada')
        ;
            writeln('No es de la U')  % ID no válido
        )
    ).
% Convertir HHMM a minutos
hhmm_to_minutos(HHMM, Minutos) :-
    H is HHMM // 100,
    M is HHMM mod 100,
    Minutos is H*60 + M.
% Convertir minutos a HH:MM
minutos_a_hhmm(Minutos, HHMM) :-
    H is Minutos // 60,
    M is Minutos mod 60,
    format(string(HHMM), "~`0t~d~2|:~`0t~d~2|", [H,M]).

calcular_tiempo(E, S) :-
    T is S - E,
    H is T // 60, %convertir a HHMM
    M is T mod 60,
    format('Tiempo: ~w horas ~w minutos~n', [H, M]).

% Guardar cambios en el .txt
guardar :-
    open('/home/zepete/Proyecto/University.txt', write, S),
    forall(
        registro(ID, Estado, E, Sal),
        format(S, 'registro(~w, ~w, ~w, ~w).~n', [ID, Estado, E, Sal])
    ),
        close(S).