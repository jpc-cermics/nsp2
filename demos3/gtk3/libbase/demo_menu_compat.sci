// popup menus of the demos built from a GMenuModel: a GtkMenu with
// gtk3, a GtkPopoverMenu attached to a parent widget with gtk4

function menu=demo_menu_from_model(model,parent)
  if gtk_get_major_version() >= 4 then
    menu = gtk_popover_menu_new_from_model(model);
    menu.set_parent[parent];
  else
    menu = gtk_menu_new_from_model(model);
    menu.attach_to_widget[parent];
  end
endfunction

function demo_menu_popup(menu)
  if gtk_get_major_version() >= 4 then
    menu.popup[];
  else
    menu.show_all[];
    menu.popup[activate_time=0];
  end
endfunction
