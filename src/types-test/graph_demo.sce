// a small example for graph_editor.sce

exec(getenv('NSP')+'/src/types-test/graph_editor.sce');

G=graph_create();
i1=G.add_node[[15,50]];
i2=G.add_node[[50,80]];
i3=G.add_node[[50,20]];
i4=G.add_node[[85,50]];
G.add_arc[i1,i2];
G.add_arc[i1,i3];
G.add_arc[i2,i4];
G.add_arc[i3,i4];
G.add_arc[i2,i3];
G.set_node[i1,value=10,color=3];
G.set_node[i4,value=-10,color=5];
for k=1:4 do G.set_arc[k,value=[k+2,1]];end
G.set_arc[5,value=2,color=5,thickness=4];

// returns when the window is closed
G=graph_editor(G);
