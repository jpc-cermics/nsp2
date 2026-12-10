// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.

// sprintf with results longer than 4096 characters: the buffer used by
// sprintf had a fixed size and a longer result overwrote the stack
// ("stack smashing detected"). The buffer now grows.

s=catenate(string(1:3000),sep=',');         // about 14000 characters
r=sprintf('a%sb',s);
if length(r) <> length(s)+2 then pause,end
if part(r,1:1)<>'a' | part(r,length(r):length(r))<>'b' then pause,end
// several long conversions and literal text in one call
r2=sprintf('%s|%s|%d|%s',s,s,12,'end');
if length(r2) <> 2*length(s)+3+2+3 then pause,end
// widths and precisions
r3=sprintf('%10000d',5);
if length(r3) <> 10000 then pause,end
r4=sprintf('%.5000f',1/3);
if length(r4) <> 5002 then pause,end
r5=sprintf('%*d',20000,7);
if length(r5) <> 20000 then pause,end
// long literal text in the format
f=part('x',ones(1,9000));
r6=sprintf(f+'%d',3);
if length(r6) <> 9001 then pause,end
// small calls after the buffer has grown, and reuse of the buffer
if sprintf('%d-%s',4,'ab') <> '4-ab' then pause,end
for k=1:50 do r=sprintf('%s%s',s,s); end
if length(r) <> 2*length(s) then pause,end
