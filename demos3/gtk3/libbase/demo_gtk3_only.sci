function y=demo_gtk3_only(name)
// with gtk4, shows that the demo name uses gtk3 widgets which do not
// exist in gtk4 and returns %t
  y = gtk_get_major_version() >= 4;
  if ~y then return; end
  dialog = gtk_message_dialog_new(type=GTK.MESSAGE_INFO,buttons=GTK.BUTTONS_CLOSE,...
				  message=sprintf("The demo %s uses gtk3 widgets which do not exist in gtk4",name));
  dialog.connect["response", demo_gtk3_only_close];
  dialog.show[];
endfunction

function demo_gtk3_only_close(dialog,response)
  dialog.destroy[];
endfunction
