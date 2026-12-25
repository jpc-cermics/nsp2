function []=demo_christmas_tree(n)
// a 3d christmas tree, variation on demo_tree
// n is the number of whorls of branches

  function A=rotz(P,a)
  // rotation of the points P (one per row) around the z axis
    A=P*[cos(a),sin(a),0; -sin(a),cos(a),0; 0,0,1];
  endfunction

  function [F,C]=branche(L)
  // a branch of length L along the x axis: the tip droops and then
  // goes up again. Needles are facets on both sides of the twig.
    m=max(4,round(2.5*L));
    F=zeros(0,3); C=zeros(4,0);
    for k=0:m-1
      s0=k/m; s1=(k+1)/m;
      x0=L*s0; x1=L*s1;
      z0=L*(-0.55*s0+0.35*s0^2); z1=L*(-0.55*s1+0.35*s1^2);
      // half width of the needles
      w=0.32*L*(1-0.8*s0);
      vert=1+floor(3*rand(1,1));
      for side=[-1,1]
        F=[F; x0,0,z0;
              x0+0.6*L/m, side*w, z0-0.25*w;
              x1+0.8*L/m, side*0.6*w, z1-0.15*w;
              x1,0,z1];
        C=[C, vert*ones(4,1)];
      end
    end
  endfunction

  function [F,C]=boule(c,r,col)
  // a ball made of two pyramids
    p=[1,0,0; 0,1,0; -1,0,0; 0,-1,0; 1,0,0];
    F=zeros(0,3); C=zeros(4,0);
    for k=1:4
      for h=[-1,1]
        T=r*[p(k,:); p(k+1,:); 0,0,h; 0,0,h];
        F=[F; T+ones(4,1)*c];
        C=[C, col*ones(4,1)];
      end
    end
  endfunction

  function [F,C]=etoile(c,r)
  // a five branches star in the x-z plane and the y-z plane
    F=zeros(0,3); C=zeros(4,0);
    for k=0:4
      a=%pi/2+2*%pi*k/5;
      T=r*[0,0,0; 0.4*cos(a-%pi/5),0,0.4*sin(a-%pi/5);
           cos(a),0,sin(a); 0.4*cos(a+%pi/5),0,0.4*sin(a+%pi/5)];
      for ang=[0,%pi/2]
        F=[F; rotz(T,ang)+ones(4,1)*c];
        C=[C, 10*ones(4,1)];
      end
    end
  endfunction

  if nargin < 1 then n=14;end

  H=20;       // height of the trunk
  F=zeros(0,3); C=zeros(4,0);

  // colors: 1:3 greens, 4:6 browns, then red, blue, magenta and gold.
  // plot3d maps [min(C),max(C)] on the colormap without its last entry,
  // which is why gold appears twice.
  cmap=[0,0.45,0; 0,0.55,0.05; 0,0.66,0.1;
        0.45,0.2,0; 0.55,0.25,0; 0.65,0.32,0;
        0.9,0,0; 0.1,0.3,1; 0.9,0,0.9; 1,0.84,0; 1,0.84,0];

  // the trunk : a truncated cone
  m=8;
  for k=0:m-1
    a0=2*%pi*k/m; a1=2*%pi*(k+1)/m;
    F=[F; 0.8*cos(a0),0.8*sin(a0),0; 0.8*cos(a1),0.8*sin(a1),0;
          0.1*cos(a1),0.1*sin(a1),H; 0.1*cos(a0),0.1*sin(a0),H];
    C=[C, (4+modulo(k,3))*ones(4,1)];
  end

  // whorls of branches, shorter and shorter when going up
  couleurs=[7,8,9,10];
  for i=0:n-1
    s=i/n;
    z=3+(H-2.5)*s;
    L=7*(1-s)+1;
    nb=max(5,round(9-4*s));
    for j=0:nb-1
      a=2*%pi*(j+0.4*rand(1,1))/nb + i*2.4;
      Lj=L*(0.85+0.3*rand(1,1));
      [Fb,Cb]=branche(Lj);
      F=[F; rotz(Fb,a)+ones(size(Fb,1),1)*[0,0,z]];
      C=[C, Cb];
      // some balls hanging at the end of the branches
      if modulo(i+j,3)==0 then
        bout=rotz([Lj,0,-0.2*Lj],a)+[0,0,z-0.45];
        [Fb,Cb]=boule(bout,0.4,couleurs(1+modulo(i+2*j,4)));
        F=[F;Fb]; C=[C,Cb];
      end
    end
  end

  // the top of the tree
  [Fb,Cb]=etoile([0,0,H+1],1.4);
  F=[F;Fb]; C=[C,Cb];

  nf=size(F,1)/4;
  plot3d(matrix(F(:,1),4,nf),matrix(F(:,2),4,nf),matrix(F(:,3),4,nf),
         colors=C,alpha=80,theta=30,flag=[-2,4,0],back_color=-2,
         colormap=cmap);
endfunction
