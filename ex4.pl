:- module('ex4',
        [author/2,
         genre/2,
         book/4
        ]).

/*
 * ****************
 * Printing result depth
 *
 * You can enlarge it, if needed.
 * ****************
 */
author(a, asimov).
author(h, herbert).
author(m, morris).
author(t, tolkien).

genre(s, science).
genre(l, literature).
genre(sf, science_fiction).
genre(f, fantasy).

book(inside_the_atom, a, s, s(s(s(s(s(zero)))))).
book(asimov_guide_to_shakespeare, a, l, s(s(s(s(zero))))).
book(i_robot, a, sf, s(s(s(zero)))).
book(dune, h, sf, s(s(s(s(s(zero)))))).
book(the_well_at_the_worlds_end, m, f, s(s(s(s(zero))))).
book(the_hobbit, t, f, s(s(s(zero)))).
book(the_lord_of_the_rings, t, f, s(s(s(s(s(s(zero))))))).

% You can add more facts.

% greater_than(X, Y) - true if X > Y
greater_than(s(_), zero).
greater_than(s(X), s(Y)) :- greater_than(X, Y).



% Given a list of (BookName, Length) pairs, finds the one with the longest length.
max_book([Book], Book). 
max_book([(Name1, Len1)|T], MaxBook) :-
    max_book(T, (Name2, Len2)),            % Recursively find the max in the tail
    ( greater_than(Len1, Len2)             % Compare lengths
      -> MaxBook = (Name1, Len1)           % If first is longer, it's the max
      ;  MaxBook = (Name2, Len2)           % Otherwise, the max stays from the tail
    ).



% Signature: max_list(Lst, Max)/2
% Purpose: true if Max is the maximum church number in Lst, false if Lst is emoty.
max_list([], _) :- fail.  
max_list([X], X).         
max_list([H|T], Max) :-
    max_list(T, TempMax),
    (greater_than(H, TempMax) -> Max = H ; Max = TempMax).





% Signature: author_of_genre(GenreName, AuthorName)/2
% Purpose: true if an author by the name AuthorName has written a book belonging to the genre named GenreName.
author_of_genre(GenreName, AuthorName) :-
    author(AuthorId, AuthorName),
    genre(GenreId, GenreName),
    book(_, AuthorId, GenreId, _).





% Signature: longest_book(AuthorName, BookName)/2
% Purpose: true if the longest book that an author by the name AuthorName has written is titled BookName.
longest_book(AuthorName, BookName) :-
    author(AuthorId, AuthorName),
    findall((Name, Length),
            book(Name, AuthorId, _, Length),
            BookList),
    max_book(BookList, (BookName, _)).