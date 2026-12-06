function y=demo_is_radio(w)
// true if w is a radio button: a GtkRadioButton with gtk3, a
// GtkCheckButton in a group with gtk4 (its indicator is then a radio)
  if gtk_get_major_version() >= 4 then
    y = %f;
    if ~is(w,%types.GtkCheckButton) then return; end
    c = w.get_first_child[];
    if is(c,%types.GtkWidget) then y = c.get_css_name[] == "radio"; end
  else
    y = is(w,%types.GtkRadioButton);
  end
endfunction
