// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// A polyline whose x and y have different sizes (P.x=... is done before
// P.y=...; with threads another graphic operation can happen in between)
// must not crash when the bounds of the axes are computed or when it is
// drawn.

xsetech(frect=[-1,-1,1,1],fixed=%f);
P=xpoly([],[],color=2);
P.x=[0.5];                       // one point in x, none in y
A=xfarc([0;1;1;1;0;360*64],color=5);   // inserted: bounds of the axes
F=get_current_figure[];
F.invalidate[];
F.process_updates[];
P.y=[0.5];                       // now consistent
F.invalidate[];
F.process_updates[];
// more points in x than in y
P.x=[0.1,0.2,0.3];
B=xfarc([0;1;1;1;0;360*64],color=3);
F.invalidate[];
F.process_updates[];
P.y=[0.1,0.2,0.3];
// empty y after a non empty polyline
P.y=[];
C=xfarc([0;1;1;1;0;360*64],color=4);
F.process_updates[];
xdel(winsid());
