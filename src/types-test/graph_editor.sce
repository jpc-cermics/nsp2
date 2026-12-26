// A small metanet-like graph editor using the Graph, Node and Arc objects.
//
// G=graph_create(); G.add_node[[15,50]]; ... 
// G=graph_editor(G)  edit G, returns when the window is closed
//                    (see graph_demo.sce)
// graph_editor(G,edit=%f)  only show G, returns immediately
//
// left button : select and move a node, an arc or an arc control point
// right button: menu
// new arc     : click the tail node, then left clicks for the intermediate
//               points, and right click on the head node
// Delete key  : delete the selected node (with its arcs) or arc
//
// G being a graph:
//   graph_layout(G,engine)  automatic placement with graphviz
//   graph_export_dot(G,fname), G=graph_import_dot(fname)
//   graph_render(G,'file.pdf')  drawing made by graphviz
//   G.set_positions[x,y]
//   G.set_bends[k,x,y], [x,y]=G.get_bends[k]  intermediate points of arc k
//   G.set_node[i,value=[...],color=c,size=s]  (s: factor of the default size)
//   G.set_arc[k,value=[...],color=c,thickness=t]
//   [node_values,arc_values] = G.get_values[]  (one column per node or arc)
//   [node_colors,arc_colors,arc_thickness,node_sizes] = G.get_style[]

// automatic placement of the nodes of G in the rectangle rect
// [xmin,ymin,xmax,ymax] with graphviz. engine is one of 'dot', 'neato',
// 'fdp', 'circo', 'twopi' (all but dot need the graphviz neato_layout
// plugin, package libgvplugin-neato-layout8 on Ubuntu).
function graph_layout(G,engine,rect=[0,0,100,100])
  if nargin < 2 then engine='dot';end
  [n,tail,head]=G.get_graph[];
  if n < 2 then return;end
  A=agraph_create(type='digraph');
  // sprintf: string() would pad the numbers with blanks
  A.add_nodes[sprintf('%d',(1:n)')];
  if size(tail,'*') > 0 then A.add_edges[[sprintf('%d',tail'),sprintf('%d',head')]];end
  // the arcs are polylines which avoid the nodes
  A.graphattr[splines='polyline'];
  A.nodeattr[shape='circle'];
  fname=getenv('NSP_TMPDIR')+'/graph_layout.plain';
  if file('exists',fname) then file('delete',fname);end
  A.layout[engine];
  ok=execstr('A.render[''plain'',fname]',errcatch=%t);
  if ~ok then lasterror();end
  if ~file('exists',fname) then
    x_message('Graphviz failed with engine '+engine);
    return;
  end
  f=fopen(fname,mode='r');S=f.get_smatrix[];f.close[];
  // lines: node name x y ...
  //        edge tail head n x1 y1 ... xn yn ...
  // (xi,yi): control points of cubic Bezier curves. For a polyline, one
  // point out of three is a vertex.
  xn=zeros(1,n);yn=zeros(1,n);count=0;
  m=size(tail,'*');
  bx=list();by=list();done=zeros(1,m);
  for k=1:m do bx(k)=[];by(k)=[];end
  for i=1:size(S,'*')
    if length(S(i)) <= 5 then continue;end
    select part(S(i),1:5)
     case 'node ' then
      [name,u,v]=sscanf(S(i),'node %s %f %f');
      k=evstr(name);xn(k)=u;yn(k)=v;count=count+1;
     case 'edge ' then
      [t,h,np]=sscanf(S(i),'edge %s %s %d');
      j=find(tail == evstr(t) & head == evstr(h) & done == 0);
      if isempty(j) then continue;end
      k=j(1);done(k)=1;
      // skip the four first words
      str=S(i);
      for l=1:4 do p=strindex(str,' ');str=part(str,p(1)+1:length(str));end
      u=[];v=[];
      for l=1:np
        [a,b]=sscanf(str,'%f %f');u($+1)=a;v($+1)=b;
        for q=1:2 do p=strindex(str,' ');str=part(str,p(1)+1:length(str));end
      end
      if np > 4 && tail(k) <> head(k) then bx(k)=matrix(u(4:3:np-3),1,-1);by(k)=matrix(v(4:3:np-3),1,-1);end
    end
  end
  if count <> n then x_message('Graphviz failed with engine '+engine);return;end
  // fit nodes and bends in the drawing frame, keeping the aspect ratio
  r=rect;
  w=[r(3)-r(1),r(4)-r(2)];
  xa=xn;ya=yn;
  for k=1:m do xa=[xa,bx(k)];ya=[ya,by(k)];end
  dx=max(xa)-min(xa);dy=max(ya)-min(ya);
  sc=1.e10;
  if dx > 0 then sc=min(sc,0.84*w(1)/dx);end
  if dy > 0 then sc=min(sc,0.84*w(2)/dy);end
  if sc == 1.e10 then sc=1;end
  cx=(r(1)+r(3))/2;cy=(r(2)+r(4))/2;
  mx=(max(xa)+min(xa))/2;my=(max(ya)+min(ya))/2;
  G.set_positions[cx + sc*(xn-mx), cy + sc*(yn-my)];
  for k=1:m
    if ~isempty(bx(k)) then G.set_bends[k,cx + sc*(bx(k)-mx), cy + sc*(by(k)-my)];end
  end
endfunction

// names of the graph colors 1,2,... in DOT files
function names=graph_color_names()
  names=['black','blue','green','cyan','red','magenta','yellow','white'];
endfunction

function name=graph_color_name(c)
  names=graph_color_names();
  if c >= 1 && c <= size(names,'*') then name=names(c);else name='black';end
endfunction

// words of str separated by sep
function words=graph_words(str,sep)
  words=m2s([]);
  while length(str) > 0 do
    p=strindex(str,sep);
    if isempty(p) then words($+1,1)=str;return;end
    if p(1) > 1 then words($+1,1)=part(str,1:p(1)-1);end
    str=part(str,p(1)+1:length(str));
  end
endfunction

// values "v1,v2,..." of a label, [] if they are not numbers
function v=graph_dot_values(str)
  v=[];
  words=graph_words(str,',');
  for i=1:size(words,'*')
    ok=execstr('[u]=sscanf(words(i),''%f'')',errcatch=%t);
    if ~ok then lasterror();v=[];return;end
    v(1,i)=u;
  end
endfunction

// writes G in the DOT file fname, keeping positions, sizes, colors,
// thickness and values. The unit of G is 7.5 points.
function graph_export_dot(G,fname)
  u=7.5;
  [n,tail,head,x,y]=G.get_graph[];
  [nv,av]=G.get_values[];
  [nc,ac,at,ns]=G.get_style[];
  S=['digraph G {';
     '  pad=0.2;';
     '  node [shape=circle, fixedsize=true, style=filled, fontsize=10];';
     '  edge [fontsize=10];'];
  for i=1:n
    str=sprintf('  %d [pos=""%.10g,%.10g!"", width=%.10g, color=%s, fillcolor=%s',...
                i,u*x(i),u*y(i),5*ns(i)*u/72,graph_color_name(nc(i)),graph_color_name(nc(i)));
    // white numbers on dark colors, as in the editor. fontcolor can not be
    // used: it would also apply to the values written outside the node
    if or(nc(i) == [1,2,5,6]) then
      str=str+sprintf(', label=<<font color=""white"">%d</font>>',i);
    else
      str=str+sprintf(', label=""%d""',i);
    end
    if size(nv,1) > 0 then
      v=nv(:,i);v=v(~isnan(v));
      if ~isempty(v) then // the values are written above the node, as in the editor
        str=str+sprintf(', xlabel=""%s"", xlp=""%.10g,%.10g""',catenate(sprintf('%.10g',v),sep=','),...
                        u*x(i),u*(y(i)+2.5*ns(i))+9);
      end
    end
    S($+1,1)=str+'];';
  end
  for k=1:size(tail,'*')
    t=tail(k);h=head(k);
    [bx,by]=G.get_bends[k];
    px=u*[x(t),bx,x(h)];py=u*[y(t),by,y(h)];
    m=size(px,'*');
    // the line starts on the border of the tail node and stops before
    // the arrow, which touches the head node
    d=[px(2)-px(1),py(2)-py(1)];
    if norm(d) > 0 then d=d/norm(d);px(1)=px(1)+2.5*ns(t)*u*d(1);py(1)=py(1)+2.5*ns(t)*u*d(2);end
    d=[px(m)-px(m-1),py(m)-py(m-1)];
    if norm(d) > 0 then d=d/norm(d);else d=[1,0];end
    ex=px(m)-2.5*ns(h)*u*d(1);ey=py(m)-2.5*ns(h)*u*d(2);
    px(m)=ex-10*d(1);py(m)=ey-10*d(2);
    // a polyline written as cubic Bezier curves
    pos=sprintf('e,%.10g,%.10g %.10g,%.10g',ex,ey,px(1),py(1));
    for i=2:m
      pos=pos+sprintf(' %.10g,%.10g %.10g,%.10g %.10g,%.10g',px(i-1),py(i-1),px(i),py(i),px(i),py(i));
    end
    str=sprintf('  %d -> %d [pos=""%s"", color=%s, penwidth=%d',t,h,pos,graph_color_name(ac(k)),at(k));
    if size(av,1) > 0 then
      v=av(:,k);v=v(~isnan(v));
      if ~isempty(v) then
        // label position: beside the middle of the middle segment
        j=max(1,floor(m/2));
        d=[px(j+1)-px(j),py(j+1)-py(j)];
        if norm(d) > 0 then d=d/norm(d);end
        str=str+sprintf(', label=""%s"", lp=""%.10g,%.10g""',catenate(sprintf('%.10g',v),sep=','),...
                        (px(j)+px(j+1))/2-14*d(2),(py(j)+py(j+1))/2+14*d(1));
      end
    end
    S($+1,1)=str+'];';
  end
  S($+1,1)='}';
  f=fopen(fname,mode='w');f.put_smatrix[S];f.close[];
endfunction

// reads a graph from the DOT file fname. Arcs are directed, the names of
// the nodes are lost and so are the labels which are not numbers. A
// layout is computed when the file does not give the node positions.
function G=graph_import_dot(fname)
  u=7.5;
  A=agread(fname);
  G=graph_create();
  names=m2s([]);nodes=list();
  ok=execstr('N=A.fstnode[]',errcatch=%t);
  while ok do
    names($+1,1)=N.nameof[];nodes($+1)=N;
    ok=execstr('N=A.nxtnode[N]',errcatch=%t);
  end
  lasterror();
  colors=graph_color_names();
  positioned=%t;
  for i=1:size(names,'*')
    N=nodes(i);
    pos=N.agget['pos'];
    if pos == '' then
      positioned=%f;
      G.add_node[[0,0]];
    else
      [a,b]=sscanf(pos,'%f,%f');
      G.add_node[[a,b]/u];
    end
    c=N.agget['fillcolor'];
    if c == '' then c=N.agget['color'];end
    j=find(colors == c);
    if ~isempty(j) then G.set_node[i,color=j(1)];end
    if N.agget['fixedsize'] == 'true' && N.agget['width'] <> '' then
      [w]=sscanf(N.agget['width'],'%f');
      if w > 0 then G.set_node[i,size=w*72/(5*u)];end
    end
    v=graph_dot_values(N.agget['xlabel']);
    if ~isempty(v) then G.set_node[i,value=v];end
  end
  k=0;bends=list();
  for i=1:size(names,'*')
    ok=execstr('E=A.fstout[nodes(i)]',errcatch=%t);
    while ok do
      H=E.head[];
      j=find(names == H.nameof[]);
      G.add_arc[i,j(1)];k=k+1;
      c=find(colors == E.agget['color']);
      if ~isempty(c) then G.set_arc[k,color=c(1)];end
      if E.agget['penwidth'] <> '' then
        [w]=sscanf(E.agget['penwidth'],'%f');
        G.set_arc[k,thickness=max(1,round(w))];
      end
      v=graph_dot_values(E.agget['label']);
      if ~isempty(v) then G.set_arc[k,value=v];end
      // pos: "e,x,y x1,y1 x2,y2 ..." (cubic Bezier curves)
      pos=E.agget['pos'];
      px=[];py=[];
      if pos <> '' then
        words=graph_words(graph_words(pos,';')(1),' ');
        for l=1:size(words,'*')
          if or(part(words(l),1) == ['e','s']) then continue;end
          [a,b]=sscanf(words(l),'%f,%f');
          px($+1)=a;py($+1)=b;
        end
      end
      np=size(px,'*');
      if np > 4 then
        bends($+1)=list(k,matrix(px(4:3:np-3),1,-1)/u,matrix(py(4:3:np-3),1,-1)/u);
      end
      ok=execstr('E=A.nxtout[E]',errcatch=%t);
    end
    lasterror();
  end
  if positioned then
    for i=1:length(bends)
      G.set_bends[bends(i)(1),bends(i)(2),bends(i)(3)];
    end
  else
    graph_layout(G,'dot');
  end
endfunction

// draws G with graphviz in the file fname, whose suffix gives the format
// (pdf, svg, png, ...). With the engine nop2 the positions are kept (it
// needs the graphviz neato_layout plugin), 'dot', 'neato', ... compute
// new ones.
function graph_render(G,fname,engine='nop2')
  words=graph_words(fname,'.');
  if size(words,'*') < 2 then error('graph_render: the file name needs a suffix');end
  tmp=getenv('NSP_TMPDIR')+'/graph_render.dot';
  graph_export_dot(G,tmp);
  A=agread(tmp);
  A.layout[engine];
  A.render[words($),fname];
endfunction

function G=graph_editor(G,edit=%t,dim=[1000,1000],popup_dim=[600,400])
  // dim: size in pixels of the drawing, popup_dim: initial size of its visible
  // part, the rest is reached with the scrollbars.
  // the functions of the editor are local to avoid name clashes. The
  // event handler is found by its name because graph_editor is waiting.

  function w=find_drawing(widget)
  // the drawing widget (GtkDrawingArea or GtkGLArea) of a graphic window
    w=[];
    if is(widget,%types.GtkDrawingArea) || is(widget,%types.GtkGLArea) then
      w=widget;return;
    end
    L=widget.get_children[];
    for i=1:length(L)
      w=find_drawing(L(i));
      if type(w,'short')<>'m' then return;end
    end
  endfunction

  function popup_menu(items,win,xc,yc)
  // (xc,yc): pixel position of the pointer in the drawing area, as given
  // to the event handler.
  // gtk4: GtkMenu does not exist anymore, the popup menu is a
  // GtkPopoverMenu built from a GMenu. items is a list of
  // list(label,sensitive,fargs), an empty label gives a separator
  // (a new section).
    global('popup_current');
    F=get_figure(win);
    drawing=find_drawing(nsp_graphic_widget(win));
    if type(drawing,'short')=='m' then return;end
    // remove the previous popup if any
    if exists('popup_current','global') && ~isempty(popup_current) then
      popup_current.unparent[];
      popup_current=[];
    end
    menu = g_menu_new();
    section = g_menu_new();
    group = g_simple_action_group_new();
    for i=1:length(items)
      it=items(i);
      if it(1)=='' then
        menu.append_section["",section];
        section = g_menu_new();
        continue;
      end
      name='a'+string(i);
      group.add_action_entries[[name,"",""]];
      action = group.lookup_action[name];
      action.set_enabled[it(2)];
      action.connect["activate",menu_action,it(3)];
      section.append_item[g_menu_item_new(it(1),'dm.'+name)];
    end
    menu.append_section["",section];
    popover = gtk_popover_menu_new_from_model(menu);
    popover.set_parent[drawing];
    popover.set_has_arrow[%f];
    popover.set_pointing_to[gdk_rectangle_new(xc,yc,1,1)];
    popover.insert_action_group["dm",group];
    popup_current=popover;
    popover.popup[];
  endfunction

  function graph_menu(win,x,y)
    G=graph_of(win);
    G.hilite_near_pt[[x,y]];
    kind=G.check_pointer[[x,y]];
    items=list();
    select kind
     case 'node' then
      items($+1)=list('New arc from node',%t,list(2,x,y,win));
      items($+1)=list('Values...',%t,list(10,x,y,win));
      items($+1)=list('Color...',%t,list(11,x,y,win));
      items($+1)=list('Size...',%t,list(13,x,y,win));
      items($+1)=list('Delete node',%t,list(3,x,y,win));
     case 'arc' then
      items($+1)=list('Add control point',%t,list(4,x,y,win));
      items($+1)=list('Remove control point',%t,list(5,x,y,win));
      items($+1)=list('Values...',%t,list(10,x,y,win));
      items($+1)=list('Color...',%t,list(11,x,y,win));
      items($+1)=list('Thickness...',%t,list(12,x,y,win));
      items($+1)=list('Delete arc',%t,list(3,x,y,win));
     else
      items($+1)=list('New node',%t,list(1,x,y,win));
      items($+1)=list('New arc',%t,list(6,x,y,win));
      items($+1)=list('',%t,list());
      items($+1)=list('Layout...',%t,list(14,x,y,win));
      items($+1)=list('Print graph',%t,list(7,x,y,win));
      items($+1)=list('Save as...',%t,list(8,x,y,win));
      items($+1)=list('Open...',%t,list(9,x,y,win));
      items($+1)=list('Import DOT...',%t,list(16,x,y,win));
      items($+1)=list('Export DOT...',%t,list(17,x,y,win));
      items($+1)=list('Render...',%t,list(18,x,y,win));
      items($+1)=list('',%t,list());
      items($+1)=list('Quit',%t,list(15,x,y,win));
    end
    popup_menu(items,win,x,y);
  endfunction

  // an entry of the popup menu is activated: args=list(kind,x,y,win)
  function menu_action(action,parameter,args)
    x=args(2);y=args(3);win=args(4);
    G=graph_of(win);
    xset('window',win);
    select args(1)
     case 1 then G.new_node[[x,y]];
     case 2 then G.new_arc[[x,y]];
     case 3 then G.delete_hilited[];
     case 4 then G.add_control[[x,y]];
     case 5 then G.remove_control[[x,y]];
     case 6 then G.new_arc[];
     case 7 then
      [n,tail,head,xn,yn]=G.get_graph[];
      print(n);print(tail);print(head);print(xn);print(yn);
     case 8 then
      fname=xgetfile();
      if fname <> "" then save(fname,graph=G);end
     case 9 then
      fname=xgetfile();
      if fname <> "" then
        load(fname);
        if exists('graph','local') then
          graph_attach(win,graph);
        end
      end
     case 10 then
      str=x_dialog('Values (empty to remove)','');
      // cancel gives an empty matrix
      if type(str,'short')=='s' then
        str=catenate(str,sep=' ');
        ok=execstr('v=['+str+']',errcatch=%t);
        if ok then G.set_selected[value=v];
        else lasterror(); x_message('Invalid values');end
      end
     case 11 then
      colors=['black';'blue';'green';'cyan';'red';'magenta';'yellow'];
      c=x_choose(colors,'Color');
      if c>0 then G.set_selected[color=c];end
     case 12 then
      c=x_choose(string((1:8)'),'Thickness');
      if c>0 then G.set_selected[thickness=c];end
     case 13 then
      sizes=['0.5';'0.75';'1';'1.5';'2';'3'];
      c=x_choose(sizes,'Size (factor of the default size)');
      if c>0 then G.set_selected[size=evstr(sizes(c))];end
     case 14 then
      engines=['dot';'neato';'fdp';'circo';'twopi'];
      c=x_choose(engines,'Graphviz layout');
      if c>0 then A=get_figure(win).children(1);
        graph_layout(G,engines(c),rect=A.frect);end
     case 15 then xdel(win);
     case 16 then
      fname=xgetfile();
      if fname <> "" then
        ok=execstr('H=graph_import_dot(fname)',errcatch=%t);
        if ok then
          graph_attach(win,H);
          graph_fit(win,H);
        else lasterror(); x_message('Cannot read '+fname);end
      end
     case {17,18} then
      fname=xgetfile(save=%t);
      if fname <> "" then
        if args(1) == 17 then
          ok=execstr('graph_export_dot(G,fname)',errcatch=%t);
        else
          if isempty(strindex(fname,'.')) then fname=fname+'.pdf';end
          ok=execstr('graph_render(G,fname)',errcatch=%t);
        end
        if ~ok then x_message(['Cannot write '+fname;lasterror()]);end
      end
    end
  endfunction

  // the graph displayed in window win
  function G=graph_of(win)
    if nargin < 1 then win=xget('window');end
    F=get_figure(win);
    A=F.children(1);
    G=A.children(1);
  endfunction

  function graph_attach(win,G)
    F=get_figure(win);
    A=F.children(1);
    A.children(1)=G;
    // kept with the window: graph_editor returns it when the window is closed
    w=nsp_graphic_widget(win);
    w.set_data[graph=G];
    F.invalidate[];
  endfunction

  // the drawing frame of the window is changed to contain the nodes of G
  function graph_fit(win,G)
    [n,tail,head,x,y]=G.get_graph[];
    if n == 0 then return;end
    xset('window',win);
    xsetech(frect=[min(0,min(x)-5),min(0,min(y)-5),max(100,max(x)+5),max(100,max(y)+5)],...
            fixed=%t,axesflag=2,clip=%f);
    get_figure(win).invalidate[];
  endfunction

  function graph_eventhandler(win,x,y,ibut,imask)
    // events received while a previous one is processed are ignored
    persistent(busy=%f);
    // the close event is received when the window does not exist anymore
    if ibut == -1000 || busy then return;end
    busy=%t;
    // busy must be reset even if an error occurs
    ok=execstr('graph_process_event(win,x,y,ibut,imask)',errcatch=%t);
    busy=%f;
    if ~ok then printf('%s\n',catenate(lasterror(),sep='\n'));end
  endfunction

  function graph_process_event(win,x,y,ibut,imask)
    G=graph_of(win);
    if ibut==-1 then
      xinfo('Mouse position is ('+string(x)+','+string(y)+')');
    elseif ibut==0 then
      G.select_and_move[[x,y]];
    elseif ibut==2 then
      graph_menu(win,x,y);
    end
  endfunction

  // the event handler does not receive the Delete and BackSpace keys: they
  // are obtained from the gtk window
  function graph_key(win,keyval)
    if keyval == 65535 || keyval == 65288 then
      G=graph_of(win);
      G.delete_hilited[];
    end
  endfunction

  function y=graph_key_gtk4(controller,keyval,keycode,state,args)
    graph_key(args(1),keyval);
    y=%f;
  endfunction

  function y=graph_key_gtk3(w,event,args)
    graph_key(args(1),event.keyval);
    y=%f;
  endfunction

  function graph_quit(w,args)
  // the editor window is closed. "destroy" can not be used: with gtk4 it is
  // only emitted when nsp releases its reference on the window.
    gtk_main_quit();
  endfunction

  if nargin < 1 then G=graph_create();end
  if edit then title='Graph editor'; else title='Graph viewer';end
  xinit(name=title,cairo=%t,opengl=%f,dim=dim,popup_dim=popup_dim);
  // the drawing frame contains [0,100]x[0,100] and all the nodes
  frect=[0,0,100,100];
  [n,tail,head,x,y]=G.get_graph[];
  if n > 0 then
    frect=[min(0,min(x)-5),min(0,min(y)-5),max(100,max(x)+5),max(100,max(y)+5)];
  end
  xsetech(frect=frect,fixed=%t,axesflag=2,clip=%f);
  F=get_current_figure();
  A=F.children(1);
  A.clip=%t;
  win=F.id;
  graph_attach(win,G);
  // without an event handler the graph can not be modified with the mouse
  if ~edit then return;end
  seteventhandler('graph_eventhandler');
  // wait until the window is closed
  w=nsp_graphic_widget(win);
  w.connect["unrealize",graph_quit];
  if gtk_get_major_version() >= 4 then
    key=gtk_event_controller_key_new();
    key.connect["key-pressed",graph_key_gtk4,list(win)];
    w.add_controller[key];
  else
    w.connect["key_press_event",graph_key_gtk3,list(win)];
  end
  gtk_main();
  // the edited graph, it can differ from the initial one (Open...)
  G=w.get_data['graph'];
endfunction
