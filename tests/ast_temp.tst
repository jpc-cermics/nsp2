// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// A method of an ast applied to a temporary object: ast.get_args[] returned
// a list owned by the ast and the temporary ast was destroyed by the call
// (segmentation fault, invalid read reported by valgrind).

function r=t1(x), r=x; endfunction

// the temporary is the result of pl2ast
L = pl2ast(t1).get_args[];
if length(L) <> 3 then pause,end
name = pl2ast(t1).get_args[](1).get_args[](2).get_args[](1).get_str[];
if name <> 't1' then pause,end

// the same with the ast in a variable
ast = pl2ast(t1);
name = ast.get_args[](1).get_args[](2).get_args[](1).get_str[];
if name <> 't1' then pause,end

// a temporary obtained by extraction from a list
L = ast.get_args[];
n = L(1).get_args[](1).get_args[](1).get_str[];
if n <> 'r' then pause,end
