// toolbars of the demos: a GtkToolbar with gtk3, a box of flat buttons
// with gtk4 (GtkToolbar and GtkToolItem do not exist in gtk4)

function toolbar=demo_toolbar_new()
  if gtk_get_major_version() >= 4 then
    toolbar = gtk_box_new(GTK.ORIENTATION_HORIZONTAL,spacing=0);
    toolbar.add_css_class["toolbar"];
  else
    toolbar = gtk_toolbar_new();
  end
endfunction

function item=demo_tool_button(icon_name,label,important)
// a tool button with an icon and a label (shown if important)
  if nargin < 3 then important=%f; end
  if gtk_get_major_version() >= 4 then
    item = gtk_button_new();
    item.set_has_frame[%f];
    box = gtk_box_new(GTK.ORIENTATION_HORIZONTAL,spacing=4);
    if icon_name <> "" then box.append[gtk_image_new_from_icon_name(icon_name)]; end
    if label <> "" then
      if important || icon_name == "" then
        box.append[gtk_label_new(mnemonic=label)];
      else
        item.set_tooltip_text[strsubst(label,"_","")];
      end
    end
    item.set_child[box];
  else
    item = gtk_tool_button_new();
    if label <> "" then
      item.set_label[label];
      item.set_use_underline[%t];
    end
    if icon_name <> "" then item.set_icon_name[icon_name]; end
    item.set_is_important[important];
  end
endfunction

function demo_toolbar_insert(toolbar,item)
// appends item to the toolbar
  if gtk_get_major_version() >= 4 then
    toolbar.append[item];
  else
    toolbar.insert[item,-1];
  end
endfunction
