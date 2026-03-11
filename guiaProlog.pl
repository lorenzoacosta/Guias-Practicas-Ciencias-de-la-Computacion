% is se usa para evaluar expresiones aritméticas cuando todos sus operandos ya están instanciados.
% Por ejemplo: X is 1 + 2, o X is A - B (solo si A y B están instanciados con números).

% = se usa para unificar dos términos. No realiza cálculos, solo verifica (o impone) que tengan la misma estructura.
% Por ejemplo: f(X) = f(3) unifica X con 3. Pero 1 + 2 = 3 falla, porque no evalúa 1 + 2.

% =:= se usa para comparar el valor numérico de dos expresiones aritméticas ya instanciadas.
% Por ejemplo: 1 + 2 =:= 3 es verdadero. X =:= 3 solo funciona si X ya está instanciado.



padre(juan, carlos).
padre(juan, luis).
padre(carlos, daniel).
padre(carlos, diego).
padre(luis, pablo).
padre(luis, manuel).
padre(luis, ramiro).
abuelo(X,Y) :- padre(X,Z), padre(Z,Y).

hijo(X, Y) :- padre(Y, X).
hermano(X, Y) :- padre(Z, Y), padre(Z, X), X \= Y.
descendiente(Y, X) :- padre(X, Y).
descendiente(Y, X) :- padre(Z, Y), descendiente(Z, X).

ancestro(X, X).
ancestro(X, Y) :- ancestro(Z, Y), padre(X, Z).

%ancestro se cuelga en un bucle, por eso defino otra funcion en la qeu cambio de orden la definicion de ancestro

ancestro2(X, X).
ancestro2(X, Y) :- padre(X, Z), ancestro2(Z, Y).

%ahora esta definicion solo me devuelve los primeros hijos, no me da los nietos y bisnietos, defino otra

ancestro3(X, X).
ancestro3(X, Y) :- padre(X, Y).
ancestro3(X, Y) :- padre(X, Z), ancestro3(Z, Y).

%3
natural(0).
natural(suc(X)) :- natural(X).
menorOIgual(X, suc(Y)) :- menorOIgual(X, Y).
menorOIgual(X,X) :- natural(X).
%se cuelga


menorOIgual2(0, X) :- natural(Y).
menorOIgual2(suc(X), suc(Y)) :- menorOIgual2(X, Y).


%4 definir juntar(L1, L2, L3) (append)

juntar([], L2, L2).
juntar([X|L1], L2, [X|L3]) :- juntar(L1, L2, L3).

%definir predicados con append
% lo comento porque ya existe
%last(L, U) :- juntar(_, [U], L).

reverso([], []).
reverso([X|XS], R) :- reverso(XS, RXS), append(RXS, [X], R).

prefijo(P, L) :- append(P, _, L).
sufijo(S, L) :- append(_, S, L).

sublista([], _).
sublista(S, L) :- append(_, SYALGOMAS, L), append(S, _ , SYALGOMAS), S \= [].

pertenece(X, L) :- append(, [X|], L).

%aplanar(+Xs, -Ys), que es verdadero sii Ys contiene los elementos de todos los niveles de
% Xs, en el mismo orden de aparición. Los elementos de Xs son enteros, átomos o nuevamente listas, de modo que
% Xs puede tener una profundidad arbitraria. Por el contrario, Ys es una lista de un solo nivel de profundidad.

aplanar([], []).
aplanar([X|XS], YS) :- is_list(X),
    aplanar(X, XPLANADA),
    aplanar(XS, XSPLANADA),
    append(XPLANADA, XSPLANADA, YS). %caso en el que el primer elemento es una lista
aplanar([X|XS],RS) :- aplanar(XS, XSPLANADA), append([X], XSPLANADA, RS).

% intersección(+L1, +L2, -L3), tal que L3 es la intersección sin repeticiones de las listas L1 y L2,
%  respetando en L3 el orden en que aparecen los elementos en L1.
interseccion(L1, L2, L3) :- interseccion_aux(L1, L2, [], IL3), reverse(IL3, L3).
interseccion_aux([], _, Acum, Acum).
interseccion_aux([X|XS], L2, Acum, Resultado) :-
    member(X, L2),
    \+ member(X, Acum),
    interseccion_aux(XS, L2, [X|Acum], Resultado).
interseccion_aux([X|XS], L2, Acum, Resultado):-
    member(X, Acum),
    interseccion_aux(XS, L2, Acum, Resultado).

%partir(N, L, L1, L2), donde L1 tiene los N primeros elementos de L, y L2 el resto. Si L tiene menos de N
%elementos el predicado debe fallar. ¾Cuán reversible es este predicado? Es decir, ¾qué parámetros pueden
%estar indefnidos al momento de la invocación?
partir(0, L, [], L).
partir(N, L, L1, L2) :-
    N >= 0,
    partirAux(N, L, [], L1I, L2),
    reverse(L1I, L1).
partirAux(_, [], _, _, _) :- fail.
partirAux(0, L, Acum, Acum, L).
partirAux(N, [X|XS], Acum, L1I, L2) :-
    N1 is N - 1,
    partirAux(N1, XS, [X|Acum], L1I, L2).

%lo defino devuelta, con append esta vez
partir2(0, L, [], L).
partir2(N, L, L1, L2):-
    N >= 0;
    partir2Aux(N, L, [], L1, L2).
partir2Aux(_, [], _, _, _) :- fail.
partir2Aux(N, [X|XS], Acum, L1, L2) :-
    N1 is N - 1;
    append(Acum, [X], Acum1);
    partir2Aux(N1, XS, Acum1, L1, L2).

%Mucho menos complicado asi:
separar(L, N, L1, L2):-
    length(L1, N),
    append(L1, L2, L).

%borrar(+ListaOriginal, +X, -ListaSinXs), que elimina todas las ocurrencias de X de la lista
%ListaOriginal.
borrar(L, X, L) :- \+ member(X, L).
borrar(L, X, R) :- append(Prefijo, [X|Sufijo], L), append(Prefijo, Sufijo, L1), borrar(L1, X, R).

sacarDuplicados(L, R) :- sacarDuplicadosAux([], L, R).
sacarDuplicadosAux(Acum, [], Acum).
sacarDuplicadosAux(Acum, [X|XS], R) :- \+ member(X, Acum), append(Acum, [X], R1), sacarDuplicadosAux(R1, XS, R).
sacarDuplicadosAux(Acum, [X|XS], R) :- member(X, Acum), sacarDuplicadosAux(Acum, XS, R).

permutacion([], []).
permutacion(L, [X|R]) :-
    member(X, L),
    borrar1(X, L, L1),
    permutacion(L1, R).
borrar1(_, [], []).
borrar1(X, L, R) :-
    append(L1, [X|L2], L),
    append(L1, L2, R).

%reparto(+L, +N, -LListas) que tenga éxito si LListas es una lista de N listas (N ≥ 1) de cualquier
%longitud - incluso vacías - tales que al concatenarlas se obtiene la lista L.

reparto(L, 1, [L]).
reparto(L, N, LListas) :-
    append(L1, Resto, L), %separo L en dos listas, luego voy a disminuir el N1
    N1 is N - 1,
    reparto(Resto, N1, RestoListas),
    LListas = [L1|RestoListas].

repartoSinVacias(L, [L]) :- L \= [].
repartoSinVacias(L, [L1|RestoListas]) :-
    append(L1, Resto, L),
    L1 \= [],
    repartoSinVacias(Resto, RestoListas).


%arboles binarios

vacio(nil).
raiz(bin(I, R, D), R).

altura(nil, 0).

altura(bin(I, _, D), A):-
    altura(I, AI),
    altura(D, AD),
    maximo(AI, AD, M),
    A is M + 1.

maximo(X, Y, X):- X >= Y.
maximo(X, Y, Y):- X < Y.

cantidadNodos(nil, 0).
cantidadNodos(bin(I, _, D), N):-
    cantidadNodos(I, NI),
    cantidadNodos(D, ND),
    N is NI + ND + 1.

inorder(nil, []).
inorder(bin(I, R, D), L):-
    inorder(I, LI),
    inorder(D, LD),
    append(LI, [R], LIR),
    append(LIR, LD, L).

arbolConInorder([], nil).
arbolConInorder(L, bin(I, R, D)):-
    dividir(L, LI, R, LD),
    arbolConInorder(LI, I),
    arbolConInorder(LD, D).

dividir(L, LI, R, LD):-
    length(L, N),
    N1 is N // 2,
    separar(L, N1, LI, [R|LD]).

abb(AB):- abbEnRango(AB, -inf, inf).
abbEnRango(nil, _, _).
abbEnRango(bin(I, R, D), Min, Max):-
    valorValido(R, Min, Max),
    abbEnRango(I, Min, R),
    abbEnRango(D, R, Max).

valorValido(X, Min, Max) :-
    (Min == -inf ; X >= Min),
    (Max == inf ; X =< Max).

abbInsertar(X, nil, bin(nil, X, nil)).
abbInsertar(X, bin(I, R, D), T2):-
    (X =< R, abbInsertar(X, I, TI), T2 = bin(TI, R, D));
    (X > R, abbInsertar(X, D, TD), T2 = bin(I, R, TD)).

% no es reversible en X, ya que al comparar X con R necesita que este instanciado si o si. Por la misma razon no es reversible en T1.
% no es reversible en T2 porque, ni teniendo instanciado T2 y T1 puedo determinar cual X fue el que se inserto, ni teniendo instanciados T2 y
% X puedo determinar cual era el arbol original. Si no admitiera insertar elementos duplicados sin embargo, si podria determinar el arbol original.


coprimos(X, Y):- generarPares(X, Y), gcd(X, Y, 1).
generarPares(X, Y):- desde(0, N), paresQSuman(N, X, Y).
paresQSuman(N, X, Y):- desde(0, X), Y is N - X.

% Generador infinito de naturales
desde(0).
desde(N) :-
    desde(M),
    N is M + 1.

filasQSumenS(0, 0, []).
filasQSumenS(N, S, [X|XS]) :-
    N > 0,
    desde(X),
    X =< S,
    S1 is S - X,
    N1 is N - 1,
    filasQSumenS(N1, S1, XS).

cuadradoSemiMagico(0, []).
cuadradoSemiMagico(N, Matriz) :-
    desde(S),
    cuadradoSemiMagico_aux(N, S, N, Matriz).

cuadradoSemiMagico_aux(_, _, 0, []).
cuadradoSemiMagico_aux(N, S, F, [Fila|Resto]) :-
    F > 0,
    length(Fila, N),
    filasQSumenS(N, S, Fila),
    F1 is F - 1,
    cuadradoSemiMagico_aux(N, S, F1, Resto).

P(Y),
not((P(Z), Z \= Y)). % Verifica que Y sea la única solución posible para P

corteMasParejo(L, L1, L2):- append(L1, L2, L), not(hayCorteMasParejo(L1, L2, L)).
hayCorteMasParejo(I, D, L):- append(I2, D2, L), esMasParejo(I2, D2, I, D), I2 \= I, D2 \= D.
esMasParejo(I2, D2, I, D):-
    sumaLista(I2, SI2),
    sumaLista(D2, SD2),
    sumaLista(I, SI),
    sumaLista(D, SD),
    abs(SI-SD) > abs(SI2-SD2).



arbol(nil).
arbol(bin(I, R, D)):-
    arbol(I), arbol(D).

nodosEnA(nil, _).
nodosEnA(bin(I, R, D), L):-
    member(R, L), 
    nodosEnA(I, L),
    nodosEnA(D, L).

nodosSinRepetidos(A, L):-
    nodosEnAux(A, L, _).
nodosEnAux(nil, L, L).
nodosEnAux(bin(Izq, Nodo, Der), LDisponibles, LRestantes) :-
    select(Nodo, LDisponibles, LMedio),
    nodosEnAux(Izq, LMedio, LIzq),
    nodosEnAux(Der, LIzq, LRestantes).

%22
esCamino(G, [X, Y]):- esArista(G, X, Y).
esCamino(G, [X, Y|Resto]):-
    esArista(G, X, Y),
    esCamino(G, [Y|Resto]).

% L deberia ser un camino simple (sin repetidos osea sin ciclos) en G que empiece en D y termine en H.
esCaminoSimple(G, D, H, [D|Resto]):-
    esCamino(G, [D|Resto]),
    last([D|Resto], H),
    noTieneRepes([D|Resto]).

noTieneRepes(L):-
    noRepesAux(L, []).
noRepesAux([], _).
noRepesAux([X|Resto], Acum):-
    not(member(X, Acum)),
    noRepesAux(Resto, [X|Acum]).

%asi esta bien, pero se puede colgar porque es muy ineficiente dado que debe primero generar un monton de caminos y recien despues
% verifica que sean simples. Se puede hacer todo de una a

caminoSimple(G, D, H, L):- caminoSimpleAux(G, D, H, [D], L).
caminoSimpleAux(G, D, D, Visitados, Camino):- reverse(Visitados, Camino).
caminoSimpleAux(G, D, H, Visitados, Camino):-
    esArista(G, D, Vecino),
    not(member(Vecino, Visitados)),
    caminoSimpleAux(G, Vecino, H, [Vecino|Visitados], Camino).

    % es hamiltoniano si es simple y tiene a todos los nodos del grafo
    caminoHamiltoniano(G, Camino):-
        Camino = [Primero|_],
        last(Camino, Ultimo),
        caminoSimple(G, Primero, Ultimo, Camino),
        todosLosNodos(G, ListaConTodosLosNodos),
        tieneATodos(Camino, ListaConTodosLosNodos).

    todosLosNodos(G, L):-todosLosNodosAux(G, [], L).
    todosLosNodosAux(G, Acum, Lista):-
        esNodo(G, N),
        not(member(N, Acum)),
        todosLosNodosAux(G, [N|Acum], Lista).
    todosLosNodosAux(_, L, L).
    % una vez que no pueda unificar mas porque no encuentra ningun otro nodo que no este en Acum, entonces va al caso base( el del final) y devuelve el acumulador.

    %tieneATodos(Lista, Todos).
    tieneATodos(_, []).
    tieneATodos(Lista, [X|Resto]):-
        member(X, Lista),
        tieneATodos(Lista, Resto).

esConexo(G):-
    todosLosNodos(G, [D|Resto]),
    esConexoAux(G, D, Resto).
esConexoAux(G, D, []).
esConexoAux(G, D, [H|RestantesPorLlegar]):-
    caminoSimple(G, D, H, L),
    esConexoAux(G, D, RestantesPorLlegar).

esEstrella(G) :-
    esConexo(G),
    esNodo(G, N),
    todasLasAristasTienenNodo(G, N).

todasLasAristasTienenNodo(G, N) :-
    not(esArista(G, X, Y), X \= N, Y \= N).

    
tieneMateriaAprobada(E, M):-
    estudiante(E),
    notas(E, M, N),
    N >= 4.

eliminarAplazos([], []).
eliminarAplazos([(E, M, N)], [(E, M, N)]):- tieneMateriaAprobada(E, M).
eliminarAplazos([(E, M, N)], []):- not(tieneMateriaAprobada(E, M)).
eliminarAplazos([(E, M, N)|Resto], [(E, M, N)|L]):-
    tieneMateriaAprobada(E, M),
    N >= 4,
    eliminarAplazos(Resto, L).
eliminarAplazos([(E, M, N)|Resto], L):-
    tieneMateriaAprobada(E, M),
    N < 4,
    eliminarAplazos(Resto, L).
eliminarAplazos([(E, M, N)|Resto], [(E, M, N)|L]):-
    not(tieneMateriaAprobada(E, M)),
    eliminarAplazos(Resto, L).

promedio(A, P):-

sumaLista([], 0).
sumaLista([X|XS], S):- sumaLista(XS, S2), S is S2 + X.

ListaNotas(E, L):-
