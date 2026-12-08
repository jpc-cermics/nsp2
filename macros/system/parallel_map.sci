function L=parallel_map(f,args,nthreads=0,env=[],stack_size=64)
// L = parallel_map(f, args, nthreads=0, env=H, stack_size=64)
// evaluates L(i) = f(args(i)) for each element of args (a list
// or a matrix) in at most nthreads threads at the same time
// (nthreads=0 means nsp_ncpus()). Each evaluation runs in its own
// interpreter (see thread_eval): f and args(i) are copied in it,
// together with the contents of the hash table env (for example
// the functions called by f which are not in a library).
// If one evaluation fails, the other ones are cancelled and an
// error is raised with the message of the failed evaluation.
  if type(f,'short') <> 'pl' then
    error("Error: first argument of parallel_map should be a function\n");
    return;
  end
  if nthreads <= 0 then nthreads = nsp_ncpus(); end
  if isempty(env) then env = hash(0); end
  n = length(args);
  L = list(); for i=1:n, L(i) = []; end
  ids = []; idx = []; next = 1;
  while next <= n || ~isempty(ids)
    // start new evaluations up to nthreads running threads
    while next <= n && size(ids,'*') < nthreads
      H = env; H.f = f; H.x = args(next);
      ids($+1) = thread_eval('y=f(x);',env=H,stack_size=stack_size);
      idx($+1) = next; next = next + 1;
    end
    [id,H,ok,err] = thread_wait_any(ids);
    k = find(ids == id);
    i = idx(k); ids(k) = []; idx(k) = [];
    if ~ok then
      // stop and join the other threads before raising the error
      if ~isempty(ids) then thread_cancel(ids); end
      for j = 1:size(ids,'*'), thread_join(ids(j)); end
      error(sprintf("Error: parallel_map: evaluation %d failed\n",i) + catenate(err,sep="\n"));
      return;
    end
    L(i) = H.y;
  end
endfunction
