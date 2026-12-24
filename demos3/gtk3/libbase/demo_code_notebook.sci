// Code Notebook
//
// A small notebook: explanations followed by nsp code cells which can
// be edited and executed. The variables are shared between the cells.
//
// The contents are read from an ordinary nsp script
// (demo_code_notebook_intro.sce) in which a line "//%% md" starts a
// block of text (commented lines) and a line "//%%" starts a code cell.

function win=demo_code_notebook(varargin)
  // the arguments given by the demo launchers are ignored
  filename = getenv('NSP')+'/demos3/gtk3/libbase/demo_code_notebook_intro.sce';
  blocks = nbdemo_parse(getfile(filename));

  win = gtk_window_new();
  win.set_title["nsp notebook"];
  win.set_default_size[720, 700];

  vbox = gtk_box_new("vertical",spacing=0);
  win.add[vbox];

  bar = gtk_box_new("horizontal",spacing=5);
  bar.set_border_width[5];
  vbox.pack_start[bar,expand=%f,fill=%f,padding=0];
  run_all = gtk_button_new(label="Run all");
  run_all.connect["clicked",nbdemo_run_all,list(win)];
  bar.pack_start[run_all,expand=%f,fill=%f,padding=0];
  reset = gtk_button_new(label="Reset");
  reset.connect["clicked",nbdemo_reset,list(win)];
  bar.pack_start[reset,expand=%f,fill=%f,padding=0];

  scrolled = gtk_scrolled_window_new();
  scrolled.set_policy[GTK.POLICY_AUTOMATIC,GTK.POLICY_AUTOMATIC];
  vbox.pack_start[scrolled,expand=%t,fill=%t,padding=0];
  page = gtk_box_new("vertical",spacing=10);
  page.set_border_width[15];
  scrolled.add[page];

  cells = list();
  for i=1:length(blocks)
    block = blocks(i);
    if block.type == 'md' then
      label = gtk_label_new(str="");
      label.set_markup[nbdemo_markup(block.lines)];
      label.set_line_wrap[%t];
      label.set_selectable[%t];
      label.set_property["xalign",0];
      page.pack_start[label,expand=%f,fill=%f,padding=0];
    else
      [view, buffer] = nbdemo_code_view(block.lines);
      frame = gtk_frame_new();
      frame.add[view];
      page.pack_start[frame,expand=%f,fill=%f,padding=0];

      hbox = gtk_box_new("horizontal",spacing=5);
      page.pack_start[hbox,expand=%f,fill=%f,padding=0];
      run = gtk_button_new(label="Run");
      run.connect["clicked",nbdemo_run_clicked,list(win,length(cells)+1)];
      hbox.pack_start[run,expand=%f,fill=%f,padding=0];

      output = gtk_text_view_new();
      output.set_editable[%f];
      output.set_cursor_visible[%f];
      output.set_monospace[%t];
      output.set_property["left-margin",30];
      page.pack_start[output,expand=%f,fill=%f,padding=0];
      cells($+1) = list(buffer, output);
    end
  end

  win.set_data[cells=cells];
  win.set_data[env=hash_create(10)];
  win.show_all[];
  // outputs are only shown once a cell has been run
  for i=1:length(cells)
    cells(i)(2).hide[];
  end
endfunction

function blocks=nbdemo_parse(S)
  // split the lines of a notebook file into a list of blocks
  blocks = list();
  type = '';
  lines = m2s([]);
  for i=1:size(S,'*')
    line = S(i);
    if part(line,1:4) == '//%%' then
      blocks = nbdemo_add_block(blocks, type, lines);
      type = 'code';
      if stripblanks(part(line,5:length(line))) == 'md' then type = 'md';end
      lines = m2s([]);
    else
      lines = [lines; line];
    end
  end
  blocks = nbdemo_add_block(blocks, type, lines);
endfunction

function blocks=nbdemo_add_block(blocks, type, lines)
  // lines preceding the first marker are ignored (type is '')
  if type == '' then return;end
  // remove the leading and trailing blank lines
  while size(lines,'*') > 0
    if stripblanks(lines(1)) <> '' then break;end
    lines(1) = [];
  end
  while size(lines,'*') > 0
    if stripblanks(lines($)) <> '' then break;end
    lines($) = [];
  end
  if size(lines,'*') == 0 then return;end
  blocks($+1) = hash(type=type, lines=lines);
endfunction

function str=nbdemo_markup(lines)
  // converts a small markdown subset to pango markup:
  // "# " and "## " titles, "- " items, `code` and paragraphs
  str = '';
  sep = '';
  for i=1:size(lines,'*')
    line = lines(i);
    if part(line,1:2) == '//' then line = part(line,3:length(line));end
    line = stripblanks(line);
    if line == '' then
      if str <> '' then sep = ascii(10)+ascii(10);end
      continue;
    end
    line = strsubst(line,'&','&amp;');
    line = strsubst(line,'<','&lt;');
    line = strsubst(line,'>','&gt;');
    line = nbdemo_inline_code(line);
    next = ' ';
    if part(line,1:3) == '## ' then
      line = '<span size=""large"" weight=""bold"">'+part(line,4:length(line))+'</span>';
      next = ascii(10);
    elseif part(line,1:2) == '# ' then
      line = '<span size=""x-large"" weight=""bold"">'+part(line,3:length(line))+'</span>';
      next = ascii(10);
    elseif part(line,1:2) == '- ' then
      line = '  • '+part(line,3:length(line));
      if sep == ' ' then sep = ascii(10);end
    end
    str = str + sep + line;
    sep = next;
  end
endfunction

function line=nbdemo_inline_code(line)
  // `code` -> <tt>code</tt>
  k = strindex(line,'`');
  n = floor(size(k,'*')/2);
  for j=n:-1:1
    i1 = k(2*j-1); i2 = k(2*j);
    line = part(line,1:i1-1)+'<tt>'+part(line,i1+1:i2-1)+'</tt>'+ ...
	   part(line,i2+1:length(line));
  end
endfunction

function [view,buffer]=nbdemo_code_view(lines)
  // an editable view for a code cell, with syntax highlighting when
  // gtksourceview is available
  if exists('gtk_source_view_new_with_buffer','function') then
    // the nsp language definition is shipped with nsp
    manager = gtk_source_language_manager_new();
    manager.append_search_path[getenv('NSP')+'/config/language-specs'];
    language = manager.get_language['nsp'];
    buffer = gtk_source_buffer_new_with_language(language);
    view = gtk_source_view_new_with_buffer(buffer);
  else
    view = gtk_text_view_new();
    buffer = view.get_buffer[];
  end
  buffer.set_text[catenate(lines,sep=ascii(10))];
  view.set_monospace[%t];
  view.set_property["left-margin",10];
  view.set_property["right-margin",10];
  view.set_property["top-margin",5];
  view.set_property["bottom-margin",5];
endfunction

function [ok,env,out]=nbdemo_eval(code, env)
  // evaluates code in the environment env and returns the output.
  // The output is captured through a diary file.
  fname = file('join',[getenv('TMPDIR','/tmp'),'nsp_notebook.out']);
  diary(fname,echo=%f,display=%f,color=%f);
  [ok,H] = execstr(code,env=env,display=%t,errcatch=%t);
  if ~ok then message = lasterror();end
  diary();
  out = nbdemo_strip_colors(getfile(fname));
  file('delete',fname);
  if ok then
    env = H;
  else
    out = [out; message];
  end
endfunction

function out=nbdemo_strip_colors(out)
  // remove the terminal color sequences (ESC [ ... m) which are used
  // when functions are displayed
  esc = ascii(27);
  for i=1:size(out,'*')
    k = strindex(out(i),esc);
    for j=size(k,'*'):-1:1
      tail = part(out(i),k(j):length(out(i)));
      m = strindex(tail,'m');
      if size(m,'*') > 0 then
	out(i) = part(out(i),1:k(j)-1) + part(tail,m(1)+1:length(tail));
      end
    end
  end
endfunction

function ok=nbdemo_run_cell(win, k)
  cells = win.get_data["cells"];
  buffer = cells(k)(1);
  output = cells(k)(2);
  code = buffer.get_text[buffer.get_start_iter[], buffer.get_end_iter[]];
  [ok,env,out] = nbdemo_eval(split(code,sep=ascii(10))', win.get_data["env"]);
  win.set_data[env=env];
  nmax = 200;
  if size(out,'*') > nmax then
    out = [out(1:nmax); sprintf('... (%d lines not shown)',size(out,'*')-nmax)];
  end
  if size(out,'*') == 0 then
    output.hide[];
  else
    out_buffer = output.get_buffer[];
    out_buffer.set_text[catenate(out,sep=ascii(10))];
    output.show[];
  end
endfunction

function nbdemo_run_clicked(button, args)
  nbdemo_run_cell(args(1), args(2));
endfunction

function nbdemo_run_all(button, args)
  // run all the cells in a fresh environment, stop at the first error
  win = args(1);
  nbdemo_reset(button, args);
  cells = win.get_data["cells"];
  for k=1:length(cells)
    if ~nbdemo_run_cell(win, k) then break;end
  end
endfunction

function nbdemo_reset(button, args)
  // forget the variables and the outputs
  win = args(1);
  win.set_data[env=hash_create(10)];
  cells = win.get_data["cells"];
  for k=1:length(cells)
    cells(k)(2).hide[];
  end
endfunction
