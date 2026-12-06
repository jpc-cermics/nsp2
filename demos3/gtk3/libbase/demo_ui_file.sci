function fname=demo_ui_file(name)
// path of the builder file name.ui of the demos: name-gtk4.ui when it
// exists and gtk4 is used (gtk3 .ui files converted with
// gtk4-builder-tool simplify --3to4)
  fname = getenv('NSP')+"/demos3/gtk3/libbase/"+name+".ui";
  if gtk_get_major_version() >= 4 then
    f4 = getenv('NSP')+"/demos3/gtk3/libbase/"+name+"-gtk4.ui";
    if file('exists',f4) then fname = f4; end
  end
endfunction
