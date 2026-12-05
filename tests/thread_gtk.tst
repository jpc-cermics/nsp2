// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// gtk and graphics used from an interpreter running in a thread
// (thread_eval): functions, methods and attributes are executed by
// the gtk main thread on behalf of the thread interpreter.

// graphic functions, graphic objects attributes and methods
// (the first graphic call also starts gtk in -nw mode)

code = ['plot2d(1:10,(1:10).^2);';
	'F = get_current_figure();';
	'n = size(F.children,''*'');';
	'A = F.children(1);';
	'A.title = ""from thread"";';
	't = A.title;';
	'F.invalidate[];';
	'w = winsid();';
	'xdel(w);'];
[H,ok,err] = thread_join(thread_eval(code));
if ~ok then pause;end
if H.n <> 1 then pause;end
if H.t <> "from thread" then pause;end
if size(H.w,'*') <> 1 then pause;end
if ~isempty(winsid()) then pause;end

// gtk functions and methods

code = ['w = gtkwindow_new();';
	'w.set_title[""abc""];';
	't = w.get_title[];';
	'w.destroy[];'];
[H,ok,err] = thread_join(thread_eval(code));
if ~ok then pause;end
if H.t <> "abc" then pause;end
// the window object (destroyed in the thread) is released by the main thread
H=[];

// signals cannot be connected from a thread

function y=cb(varargin); y=%t; endfunction
code = ['w = gtkwindow_new();';
	'w.connect[""destroy"",cb];'];
[H,ok,err] = thread_join(thread_eval(code,env=hash(cb=cb)));
if ok then pause;end
if isempty(strindex(catenate(err),'cannot be used in a thread')) then pause;end
H.w.destroy[];

// the main interpreter is not affected

if ~isempty(lasterror()) then pause;end
