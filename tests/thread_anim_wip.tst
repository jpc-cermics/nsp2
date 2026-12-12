// -*- Mode: nsp -*-
// Copyright (C) 2026 J.P Chancelier Cermics/Enpc
//
// WORK IN PROGRESS: not in tests/Makefile (it opens real graphic windows
// and, with the branch thread-current-window, it crashes from time to time).
//
// Three animation demos (demos3/graphics/libdemo) run at the same time, each
// in its own thread and its own graphic window. After the join, the content
// of each window is printed: a window must contain the objects of its own
// demo only (demo_anim_1: arc, arrows, text, polyline; demo_anim_2: two arcs
// and a polyline of 100 points; demo_anim_3: arcs and polylines).
//
// To run it (needs a display):
//   DISPLAY=:0 bin/scilex -ns -nw -e "exec('tests/thread_anim_wip.tst');exit" < /dev/null
// A script which stops on an error without calling exit waits for ever on
// stdin: always use the exit above.
//
// To count the crashes over 20 runs (a crash is a signal: exit code >= 128;
// an exit code 1 is an nsp error, not a crash):
//   sg=0; for i in $(seq 1 20); do
//     DISPLAY=:0 timeout 100 bin/scilex -ns -nw -e "exec('tests/thread_anim_wip.tst');exit" \
//       < /dev/null > /dev/null 2>&1; r=$?; [ $r -ge 128 ] && sg=$((sg+1)); done; echo $sg
//
// History (2026-12-12): on master 0/20; on branch thread-current-window
// (current window and current figure per interpreter) 6 to 8 crashes/20, in
// int_matint_cells_setrowscols (matint.c) called by  P{k}.x=[P{k}.x,...]  of
// demo_anim_3, cause not found (see the thread-eval-design note of the memory).

add_lib('NSP/demos3/graphics/libdemo');
names=['demo_anim_1','demo_anim_2','demo_anim_3'];
ids=[];
for k=1:size(names,'*')
  ids(k)=thread_eval(['xset(''window'','+string(k)+');';names(k)+'();']);
end
for k=1:size(ids,'*')
  [H,ok,err,out]=thread_join(ids(k));
  printf("%s ok=%s\n",names(k),string(ok));
  if ~ok then printf("  err: %s\n",catenate(err,sep=' | ')); end
end
for k=1:size(names,'*')
  xset('window',k);
  F=get_current_figure[];
  s='';
  for a=1:size(F.children,'*')
    A=F.children(a);
    for i=1:size(A.children,'*')
      o=A.children(i);
      t=type(o,'string');
      if t=='Polyline' then t=t+sprintf('[%d]',size(o.x,'*')); end
      s=s+t+' ';
    end
  end
  printf("window %d (%s): %s\n",k,names(k),s);
end
xdel(winsid());
