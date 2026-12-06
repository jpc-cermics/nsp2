function L=demo_widget_children(widget)
// children of a widget as a list, with gtk3 (containers) and gtk4
  if gtk_get_major_version() >= 4 then
    L = widget.get_children[];
  elseif is(widget,%types.GtkContainer) then
    L = widget.get_children[];
  else
    L = list();
  end
endfunction
