// scaling demo of the graph editor: a k x k grid with random node
// positions and some diagonal arcs. Change k and exec again.

if ~exists('k') then k=30;end

graph_no_example=%t;
exec(getenv('NSP')+'/src/types-test/graph_editor.sce');

function graph_big(k)
  win=graph_editor();
  xsetech(frect=[0,0,10*k,10*k],fixed=%t,axesflag=2,clip=%f);
  G=graph_of(win);
  tic();
  J=4*rand(2,k*k)-2;
  for i=1:k
    for j=1:k
      p=(i-1)*k+j;
      G.add_node[[10*j-5,10*i-5]+J(:,p)'];
    end
  end
  m=0;
  for i=1:k
    for j=1:k
      p=(i-1)*k+j;
      if j<k then G.add_arc[p,p+1];m=m+1;end
      if i<k then G.add_arc[p,p+k];m=m+1;end
      if i<k && j<k && rand(1,1) < 0.2 then G.add_arc[p,p+k+1];m=m+1;end
    end
  end
  // the diagonal nodes are highlighted
  for i=1:k do G.set_node[(i-1)*k+i,color=5];end
  printf("graph with %d nodes and %d arcs built in %.2f s\n",k*k,m,toc());
  F=get_figure(win);
  F.invalidate[];
endfunction

graph_big(k);
