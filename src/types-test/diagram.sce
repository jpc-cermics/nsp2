// test program for a scicos-like editor 
// this works with objects of src/gobjects 

// to be done:  length and size for a diagram should return the number of children 

function C=draw_vanne()
// this function use a graphic window to create a graphic 
// and encapsulate the graphic in a new compound 
// the compound is returned by the function 
  new_win=%t
  if new_win then 
    win=xget('window');
    xset('window',30);
    xrect(0,0,10,10);
  end
  F=get_current_figure();
  F.draw_latter[];
  F.start_compound[];
  // test function for block drawing 
  orig=[0,0]
  sz=[10,10];
  xfpolys(orig(1)+[5,5,5;10,7,0;10,3,0]*sz(1)/10,...
	  orig(2)+[2,2,2;4,7,0;0,7,4]*sz(2)/10,[15,15,15]);
  xfarcs([orig(1)+3*sz(1)/10;orig(2)+sz(2);4*sz(1)/10;6*sz(2)/10;0;180*64],15)
  xarcs([orig(1)+3*sz(1)/10;orig(2)+sz(2);4*sz(1)/10;6*sz(2)/10;0;180*64],1);
  xset('font',2,6);
  xstringb(orig(1),orig(2),'String',sz(1),sz(2));
  C=F.end_compound[];
  if new_win then 
    xset('window',win);
  end
  C= C.full_copy[];
  C.unlink[];
  xdel(30);
endfunction;

function C=draw_gmatrix()
// this function use a graphic window to create a graphic 
// and encapsulate the graphic in a new compound 
// the compound is returned by the function 
  new_win=%t
  if new_win then 
    win=xget('window');
    xset('window',30);
    xrect(0,0,10,10);
  end
  F=get_current_figure();
  F.draw_latter[];
  F.start_compound[];
  Matplot1(rand(40,40)*30,[0,0,10,10]);
  C=F.end_compound[];
  if new_win then 
    xset('window',win);
  end
  C= C.full_copy[];
  C.unlink[];
  xdel(30);
endfunction;

function im=draw_tumbi()
  im = grimage_create(x=0,y=0,w=10,h=10,fname=getenv('NSP')+'/config/tumbi.svg');
endfunction;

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

function [x,y]=user2pixel(win,xc,yc)
// pixel position in the drawing area of window win of the point (xc,yc)
// given in user coordinates (the map is affine and is obtained from the
// inverse conversion of the axes).
  F=get_figure(win);
  [p0,A]=F.axes_pt[0,0];
  [p1,A]=F.axes_pt[100,100];
  x=round((xc-p0(1))*100/(p1(1)-p0(1)));
  y=round((yc-p0(2))*100/(p1(2)-p0(2)));
endfunction

function popup_action(action,parameter,args)
// an entry of a popup menu is activated: args=list(kind,fargs)
// kind=1: objet_menuitem_response, kind=2: menuitem_response
  select args(1)
   case 1 then objet_menuitem_response(action,args(2));
   case 2 then menuitem_response(action,args(2));
  end
endfunction

function popup_menu(items,win,xc,yc)
// gtk4: GtkMenu does not exist anymore, the popup menu is a
// GtkPopoverMenu built from a GMenu. items is a list of
// list(label,sensitive,kind,fargs), an empty label gives a separator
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
    action.connect["activate",popup_action,list(it(3),it(4))];
    section.append_item[g_menu_item_new(it(1),'dm.'+name)];
  end
  menu.append_section["",section];
  popover = gtk_popover_menu_new_from_model(menu);
  popover.set_parent[drawing];
  popover.set_has_arrow[%f];
  [x,y]=user2pixel(win,xc,yc);
  popover.set_pointing_to[gdk_rectangle_new(x,y,1,1)];
  popover.insert_action_group["dm",group];
  popup_current=popover;
  popover.popup[];
endfunction

function w=create_object_menu (win,x,y)
// midle button menu construction 
// version where selection is a list 
    
  global('GF');
  s_win='win'+string(win);
  
  // check if pointer is over an object 
  
  [k,hilited] = GF(winid).check_pointer[[x,y]]; 
  if k == %f then 
    create_right_menu (win,x,y);w=[];
    return 
  end

  // if pointer is over an object 
  // we have to check if object is hilited 
  // if it is then ok 
  // if it is not then we have to select it unselect 
  // others then continue 
  
  if ~hilited  then 
    rep=GF(s_win).select_and_hilite[[x,y]];
  end
    
  // now selection should not be empty 
  
  L= GF(s_win).get_selection_as_diagram[];
  
  items=list();
  if L.get_nobjs[]<>0 then 
    if L.get_nobjs[]==1 then  
      [ok, Lo] = GF(s_win).get_selection[];
      name = type(Lo,'string')
    else
      name = 'Agregation '
    end
    // title of the menu
    items($+1)=list(name+' Menu',%f,1,list());
    items($+1)=list('',%t,1,list());
  else
    name = 'void';
  end
  nosel = L.get_nobjs[]==0;
  items($+1)=list('Delete',~nosel,1,list(1,win));
  if name == 'Link' then 
    items($+1)=list('add control point',%t,1,list(2,x,y,win));
    items($+1)=list('remove control point',%t,1,list(3,x,y,win));
  end
  if name == 'GridBlock' then 
    items($+1)=list('edit super block',%t,1,list(6,x,y,win));
  end
  items($+1)=list('Copy',~nosel,1,list(4,x,y,win));
  popup_menu(items,win,x,y);
  w=[];
endfunction 

function objet_menuitem_response(w,args) 
// This function is the activated handler 
// when an object menu is activated 
//  
  global('GF');
  printf("Menu item [%d] activated for win=%d\n",args(1),args($));
  win='win'+string(args($))
  select args(1) 
   case 1 then  
    // delete hilited objects 
    GF(win).delete_hilited[] ; 
   case 2 then  
    // add a control to a link 
    GF(win).hilite_near_pt[[args(2),args(3)]];
    GF(win).select_link_and_add_control[[args(2),args(3)]];
   case 3 then  
    // remove a link control 
    GF(win).hilite_near_pt[[args(2),args(3)]];
    GF(win).select_link_and_remove_control[[args(2),args(3)]];
   case 4 then 
    // copy selection into the clipboard 
    // Note that get_selection_as_diagram returns a full copy.
    L= GF(win).get_selection_as_diagram[];
    if L.get_nobjs[]<>0 then GF('clipboard') = list(L);
    else x_message('No selection');end 
   case 5 then 
    // paste selection 
    if GF.iskey['clipboard'] then 
      if length(GF('clipboard'))<> 0 then
	L= GF('clipboard')(1);
	GF(win).insert_diagram[L,[args(2),args(3)]];
	//x_message('Paste multiple');
      else 
	x_message('Clipboard is empty');end 
    end
    // GF('clipboard') = list();
   case 6 then 
    // edit a super block 
    // printf("enter super block edit\n");
    [test,obj]= GF(win).get_selection[];
    xinit(name='Super Block',dim=[1000,1000],popup_dim=[600,400])
    newwin= xget('window');
    xsetech(arect=[0,0,0,0]);
    newgf=obj.edit[];
    winid= 'win'+string(newwin);
    GF(winid)= newgf;
    F=get_figure(newwin);
    A=F.children(1);
    A.clip = %t; // do or do not clip inside the axes frame.
    A.children(1)= newgf;
    F.invalidate[];
    seteventhandler('my_eventhandler');
  end
endfunction

function create_right_menu (win,xc,yc)
// right button menu construction 
  global('GF');
  s_win='win'+string(win);
  items=list();
  tags = ['link';'block (tumbi)';'block (matrix)';'block (vanne)';'block (string)';'block (test)';
	  'connector';'empty super block';'selection to super block']
  [test,obj]= GF(s_win).get_selection[];
  for i=1:size(tags,'*')
    // the last entry needs a selection
    items($+1)=list(tags(i),test || i<size(tags,'*'),2,list(i,xc,yc,win));
  end
  items($+1)=list('',%t,2,list());
  items($+1)=list('Copy',test,2,list(10,xc,yc,win));
  items($+1)=list('Paste',GF.iskey['clipboard'] && length(GF('clipboard'))==1,2,list(11,xc,yc,win));
  items($+1)=list('',%t,2,list());
  items($+1)=list('Save as...',%t,2,list(12,win));
  items($+1)=list('Open...',%t,2,list(13,win));
  popup_menu(items,win,xc,yc);
endfunction

function menuitem_response(w,args) 
// right button menu activation 
  global('GF');
  //printf("Menu item [%d] activated \n",args(1));
  win='win'+string(args($));
  select args(1) 
   case 1 then  GF(win).new_link[];
   case 2 then  GF(win).new_block[[args(2),args(3)],0];
   case 3 then  GF(win).new_block[[args(2),args(3)],1];
   case 4 then  GF(win).new_block[[args(2),args(3)],2];
   case 5 then  GF(win).new_block[[args(2),args(3)],3];
   case 6 then  GF(win).new_block[[args(2),args(3)],4];
   case 7 then  GF(win).new_connector[] ;
   case 8 then  GF(win).new_gridblock[] ;
   case 9 then  GF(win).new_gridblock_from_selection[] ;
   
   case 10 then 
    // copy selection into the clipboard 
    L= GF(win).get_selection_as_diagram[];
    if L.get_nobjs[]<>0 then GF('clipboard') = list(L);
    else x_message('No selection');end 
   case 11 then  
    // paste selection 
    if GF.iskey['clipboard'] then 
      if length(GF('clipboard'))<> 0 then
	L= GF('clipboard')(1);
	GF(win).insert_diagram[L,[args(2),args(3)]];
      else 
	x_message('Clipboard is empty');end 
    end
    //GF('clipboard') = list();
   case 12 then  
    fname = xgetfile();
    if fname <> "" then 
      save(fname,diagram=GF(win));
    end
   case 13 then 
    fname = xgetfile();
    if fname <> "" then 
      load(fname);
      if exists('diagram') then 
	diagram.attach_to_window[args($)];
	GF(win)=diagram;
      end
    end
  end
endfunction

function my_eventhandler(win,x,y,ibut,imask)
  global('gr_objects');
  global('GF');
  global('count');
  global('poo');
  //if isempty(poo) then poo=1;end
  //printf("in event handler %d\n",poo);
  //poo= poo+1;
  // keys are described in src/gtk2/codegen/keysyms.sce
  // mask in gdk-types.defs are accessible in GDK hash table.
  // shift-mask GDK.SHIFT_MASK 
  // control-mask GDK_CONTROL_MASK 
  // if ibut<>-1 then printf("ibutton = %d, mask = %d\n",ibut,imask);end 
  winid= 'win'+string(win);
  if count == 1 then 
    printf("event handler aborted =%d\n",count)
    return
  end
  count = 1;
  if ibut == -100 then 
    printf('window killed ')
  elseif ibut==-1 then 
    xinfo('Mouse position is ('+string(x)+','+string(y)+')')
  elseif ibut==0 then 
    // left press 
    if iand(imask,GDK.SHIFT_MASK) 
      // add to selection and move the whole stuff 
      GF(winid).select_and_move_list[[x,y]];
    elseif iand(imask,GDK.CONTROL_MASK) 
	// toggle the selection 
	// printf("control -press \n");
	GF(winid).select_and_toggle_hilite[[x,y]];
    else
      // select the new, unhilite others and move selected 
      GF(winid).select_and_move[[x,y]];
    end
  elseif ibut==1 then 
    // midle press 
  elseif ibut==2 then 
    // right press
    create_object_menu (win,x,y);
  elseif ibut==3 then 
    // a double click 
    x_message('double click');
    getcolor();
  elseif ibut==100 
    x_message('100');
    x_message('click on d: 99');
    //gr_delete();
  elseif ibut==99
    x_message('click on c: 99');
    //gr_copy();
  elseif ibut == 65288 || ibut == 65535 
    // Delete and supr keys -> delete hilited objects 
    GF(winid).delete_hilited[] ; 
  else
    xinfo('Mouse action: ['+string(ibut)+']');
    // test a popup menu 
    //
  end
  count=0;
endfunction

// plusieurs fonctions de test pour draw_vanne 

function draw_plot3d(rect)
// test function for block drawing 
  print(rect)
  [wrect,frect,vv,arect]=xgetech();
  wx= (rect(1)-frect(1))/(frect(3)-frect(1));
  wy= abs(rect(2)-frect(4))/(frect(4)-frect(2));
  ww= rect(3)/(frect(3)-frect(1));
  wh= rect(4)/(frect(4)-frect(2));
  xsetech(wrect=[wx,wy,ww,wh],arect=ones_new(1,4)/8);
  plot3d();
  xsetech(wrect=wrect,frect=frect,arect=arect);
endfunction;

function draw_scope(rect)
// test function for block drawing 
  orig=[rect(1),rect(2)-rect(4)];
  sz=[rect(3),rect(4)];
  //B=CLOCK_f('define');
  B=SCOPE_f('define');
  str=B.graphics.gr_i(1);
  execstr(str);
endfunction;

gtk_logo = getenv('NSP')+'/demos3/gtk3/libbase/demo_images/gtk-logo-rgb.gif';
global gtk_logo_pixbuf;
gtk_logo_pixbuf = gdk_pixbuf_new_from_file(gtk_logo);

function draw_gtk_logo(rect)
// test function for block drawing 
  global gtk_logo_pixbuf;
  xdraw_pixbuf(gtk_logo_pixbuf,0,0,rect(1),rect(2),rect(3),rect(4));
endfunction;

function F= diagram()
// build a diagram non interactively 
// XXXXX: Il faut faire attention car les 
// liens sont faits avec des refs (adresses) aux objets 
// nsp et pas aux adresses des structures pointées. 
// Cela fait que si on copie les objets lors de 
// l'insertion tout devient faux 
// La fonction F.insert doit tenir compte de cela 
// et metre à jour les pointeurs.
  
  F=%types.GFrame.new[[0,0,100,100],[0,0,100,100],-1];
  B1=%types.Block.new[[10,80,10,10],color=6,background=7];
  F.insert[B1];
  B2=%types.Block.new[[25,80,10,10],color=6,background=7];
  F.insert[B2];
  B3=%types.Block.new[[40,80,10,10],color=6,background=7];
  F.insert[B3];
  // we fix the lock points 
  B4=%types.Block.new[[40,80,10,10],color=6,background=7];
  // ior(dir,ishift(type,4))
  // with :
  // dir = LD_NORTH=0, LD_SOUTH=1, LD_EAST=2, LD_WEST=3, LD_ANY=4;
  // type = L_IN=0 ,L_OUT=1 ,L_EVIN=2 ,L_EVOUT=3 , L_SQP=4 , L_SQM=5 ;
  B4.set_locks_pos[[0.80;0.0;ior(4,ishift(2,4))]]
  F.insert[B4];
  L=%types.Link.new[[0,10;0,10]];
  L.connect[0,B1,1];  L.connect[1,B2,1];
  F.insert[L];
  L=%types.Link.new[[0,10;0,10]];
  L.connect[0,B2,2];  L.connect[1,B3,2];
  F.insert[L];
endfunction;
  
if ~exists('GF','global') then 
  global('GF');
  GF=hash_create(6);
end

xinit(cairo=%t,opengl=%f,dim=[1000,1000],popup_dim=[600,400])
xsetech(frect=[0,0,100,100],fixed=%t,axesflag=2,clip=%f);
F=get_current_figure();
A=F.children(1);
A.clip = %t; // do or do not clip inside the axes frame.
winid= 'win'+string(F.id);
D=diagram_create()
GF(winid)= D;
A=F.children(1);
A.children(1)=D;
x=10*linspace(0,2*%pi,300);
y=20*(1+cos(2*x/10));
cu = curve_create(Pts=[x',y'],color=3,width=2);
A.children($+1)=cu ;
F.invalidate[];
seteventhandler('my_eventhandler');





