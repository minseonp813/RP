# CEIV and CEIC: single-solver (Z3) matrix tests in R.
# CEIV: v5 augmented expenditure matrices and their equivalent ordinal test.
# CEIC: v6 linear coefficient matrix (I), (S), (P), (B).
# Z3 is the sole optimization/feasibility solver for both indices.
# GMP performs exact arithmetic for independent certificate verification.
# No Python runtime is used by this R implementation.

.collective_file<-tryCatch(sys.frame(1)$ofile,error=function(e)NULL)
if(is.null(.collective_file)) {
  ff<-grep('^--file=',commandArgs(FALSE),value=TRUE)
  if(length(ff)).collective_file<-sub('^--file=','',ff[1])
}
.collective_root<-if(length(.collective_file))dirname(dirname(normalizePath(.collective_file))) else getwd()
local_lib <- Sys.getenv('COLLECTIVE_R_LIB',file.path(.collective_root,'R-library'))
if (nzchar(local_lib)) .libPaths(c(local_lib, .libPaths()))
stopifnot(requireNamespace('haven', quietly=TRUE), requireNamespace('gmp', quietly=TRUE), requireNamespace('jsonlite', quietly=TRUE))
Q <- gmp::as.bigq
qtext <- function(x) as.character(x)
qnum <- function(x) as.numeric(x)
atomic_write <- function(path,writer) {
  tmp<-tempfile(pattern=paste0(basename(path),'.'),tmpdir=dirname(path))
  on.exit(if(file.exists(tmp))unlink(tmp),add=TRUE)
  writer(tmp)
  if(suppressWarnings(file.rename(tmp,path)))return(invisible(TRUE))
  # Some Windows filesystems do not replace an existing destination.
  backup<-paste0(path,'.previous')
  if(file.exists(path)) {
    if(!file.copy(path,backup,overwrite=TRUE))stop('Could not preserve the previous output')
    if(!file.remove(path))stop('Could not replace output')
  }
  if(!file.rename(tmp,path)) {
    if(file.exists(backup))file.copy(backup,path,overwrite=TRUE)
    stop('Publishing output failed; previous output preserved')
  }
  if(file.exists(backup))unlink(backup)
  invisible(TRUE)
}

closure <- function(W) {
  diag(W) <- TRUE
  for (k in seq_len(nrow(W))) W <- W | outer(W[,k], W[k,], '&')
  W
}
garp_cost <- function(D) {
  n <- nrow(D)
  W <- base::matrix(as.logical(D <= 0), n, n)
  S <- base::matrix(as.logical(D < 0), n, n)
  !any(closure(W) & t(S))
}
costs <- function(a, bundles=a) {
  # Integer numerator of p_r.x_s divided by own expenditure numerator.
  E <- outer(a$iy, bundles$x) + outer(a$ix, bundles$y)
  own <- a$x*a$iy+a$y*a$ix
  gmp::matrix(Q(as.vector(E))/Q(rep(own,nrow(bundles))),nrow(a),nrow(bundles))
}
individual_garp <- function(a,e) garp_cost(costs(a)-e)

calibrate <- function(a, stored, epsilon=Q('1/1000000')) {
  if (stored==1) exact <- Q(1) else {
    ratios <- costs(a); differences <- abs(qnum(ratios)-stored)
    k <- which.min(differences)
    if (differences[k]>5e-15) stop('Stored CCEI cannot be recovered from exact expenditure ratios')
    exact <- ratios[k]
  }
  attained <- individual_garp(a,exact)
  used <- if (attained) exact else exact-epsilon
  if (used<=0 || !individual_garp(a,used)) stop('Calibrated individual GARP fails')
  list(original=exact, used=used, adjusted=!attained)
}

choice_block <- function(d, rounds) {
  d <- d[order(d$round_number),]
  if (!identical(as.integer(d$round_number),as.integer(rounds))) stop('Missing/duplicate rounds')
  a <- data.frame(x=as.numeric(d$coord_x),y=as.numeric(d$coord_y),ix=as.numeric(d$intercept_x),iy=as.numeric(d$intercept_y))
  if (anyNA(a) || any(!is.finite(as.matrix(a))) || any(as.matrix(a)!=round(as.matrix(a))) ||
      any(a$ix<=0|a$iy<=0|a$x<0|a$y<0|a$x+a$y==0)) stop('Invalid raw price/choice values')
  a
}
load_cases <- function(root, epsilon=Q('1/1000000')) {
  d <- file.path(root,'data')
  panel <- as.data.frame(haven::read_dta(file.path(d,'panel_group.dta')))
  member <- as.data.frame(haven::read_dta(file.path(d,'panel_individual.dta')))
  wide <- as.data.frame(haven::read_dta(file.path(d,'panel_final.dta')))
  raw <- lapply(c('base_raw.dta','end_raw.dta'),function(f) as.data.frame(haven::read_dta(file.path(d,f))))
  panel <- panel[order(panel$group_id,panel$post),]
  key <- paste(panel$group_id,panel$post,sep='_')
  if (anyDuplicated(key)) stop('Duplicate pair-wave key')
  mi <- paste(member$group_id,member$post,member$id,sep='_')
  if (anyDuplicated(mi)) stop('Duplicate individual-wave key')
  raw <- lapply(raw,function(a) split(a,a$group_id))
  cases <- vector('list',nrow(panel))
  for (k in seq_len(nrow(panel))) {
    r <- panel[k,]; ids <- c(as.character(r$id_mover),as.character(r$id_nonmover)); gid <- as.character(r$group_id); post <- as.integer(r$post)
    if (length(unique(ids))!=2 || gid!=paste(sort(ids,decreasing=TRUE),collapse='')) stop('Noncanonical group ID')
    pair <- raw[[post+1]][[gid]]; ind <- vector('list',2); cal <- vector('list',2)
    for (m in 1:2) {
      ind[[m]] <- choice_block(pair[pair$id==ids[m]&pair$round_number<=18,],1:18)
      stored <- r[[paste0('ccei_',m)]]
      mr <- member[match(paste(gid,post,ids[m],sep='_'),mi),]
      wr <- wide[match(gid,wide$group_id),]
      if (is.na(mr$id) || mr$partner_id!=ids[3-m] || mr$ccei_i!=stored ||
          wr[[paste0('ccei_',m,'_',c('base','end')[post+1])]]!=stored) stop('Member/CCEI linkage mismatch')
      cal[[m]] <- calibrate(ind[[m]],stored,epsilon)
    }
    grp <- choice_block(pair[pair$id==ids[1]&pair$round_number>=19,],19:36)
    grp2 <- choice_block(pair[pair$id==ids[2]&pair$round_number>=19,],19:36)
    if (!identical(grp,grp2)) stop('Repeated group choices disagree')
    meta <- data.frame(group_id=gid,post=post,wave=c('base','end')[post+1],group_wave_id=key[k],
      member_i_id=ids[1],member_j_id=ids[2],CEI=as.numeric(r$cei_g),CEI_untempered=as.numeric(r$cei_g_untempered),
      ccei_i=as.numeric(r$ccei_1),ccei_j=as.numeric(r$ccei_2),ccei_group=as.numeric(r$ccei_g),
      e_i=qnum(cal[[1]]$used),e_j=qnum(cal[[2]]$used),e_i_exact=qtext(cal[[1]]$used),e_j_exact=qtext(cal[[2]]$used),
      e_i_adjusted=cal[[1]]$adjusted,e_j_adjusted=cal[[2]]$adjusted,stringsAsFactors=FALSE)
    cases[[k]] <- list(meta=meta,ind=ind,group=grp,e=lapply(cal,`[[`,'used'))
  }
  cases
}

smt_q <- function(x) {
  v <- qtext(x)
  vapply(v,function(s) {
    negative <- startsWith(s,'-'); if (negative) s <- substring(s,2)
    parts <- strsplit(s,'/',fixed=TRUE)[[1]]
    out <- if (length(parts)==1) parts else paste0('(/ ',parts[1],' ',parts[2],')')
    if (negative) paste0('(- ',out,')') else out
  },character(1),USE.NAMES=FALSE)
}
smt_sum <- function(parts) if (!length(parts)) '0' else if (length(parts)==1) parts else paste0('(+ ',paste(parts,collapse=' '),')')
smt_linear <- function(index,a) {
  keep <- as.logical(a!=0);index<-index[keep];a<-a[keep]
  if(!length(index))return('0')
  smt_sum(paste0('(* ',smt_q(a),' x',index,')'))
}
parse_values <- function(lines,n) {
  txt <- paste(lines,collapse=' ')
  tokens <- regmatches(txt,gregexpr('\\(|\\)|[^()[:space:]]+',txt))[[1]]; pos<-1L
  parse <- function() {
    tok<-tokens[pos];pos<<-pos+1L
    if(tok!='(') return(tok)
    out<-list()
    while(tokens[pos]!=')') out[[length(out)+1L]]<-parse()
    pos<<-pos+1L;out
  }
  evalq <- function(v) {
    if (is.character(v)) return(Q(sub('\\.0+$','',v)))
    if(v[[1]]=='/') return(evalq(v[[2]])/evalq(v[[3]]))
    if(v[[1]]=='-') return(-evalq(v[[2]]))
    stop('Unexpected rational model expression')
  }
  tree<-parse(); ans<-Q(rep(0,n));seen<-integer()
  for (pair in tree) {
    id<-as.integer(sub('^x','',pair[[1]]))
    if(is.na(id)||id<1||id>n||id%in%seen)stop('Invalid model variable')
    ans[id]<-evalq(pair[[2]]);seen<-c(seen,id)
  }
  list(value=ans,seen=seen)
}
z3_check <- function(constraints,n,z3,seconds,values=seq_len(n)) {
  input<-tempfile(fileext='.smt2');output<-tempfile(fileext='.out');on.exit(unlink(c(input,output)))
  arithmetic<-Sys.getenv('COLLECTIVE_ARITH_SOLVER','6')
  if(!arithmetic%in%c('2','6'))stop('COLLECTIVE_ARITH_SOLVER must be 2 or 6')
  writeLines(c('(set-logic QF_LRA)',paste0('(set-option :smt.arith.solver ',arithmetic,')'),paste0('(set-option :timeout ',as.integer(seconds*1000),')'),
    paste0('(declare-fun x',seq_len(n),' () Real)'),paste0('(assert ',constraints,')'),'(check-sat-using (then simplify solve-eqs smt))',
    paste0('(get-value (',paste0('x',values,collapse=' '),'))')),input)
  start<-proc.time()[3]
  suppressWarnings(system2(z3,c(paste0('-T:',ceiling(seconds)+1),shQuote(input)),stdout=output,stderr=output,timeout=ceiling(seconds)+3))
  lines<-readLines(output,warn=FALSE); status<-if(length(lines)&&lines[1]%in%c('sat','unsat')) lines[1] else 'unknown'
  result<-list(status=status,seconds=unname(proc.time()[3]-start))
  if(status=='sat') {
    parsed<-tryCatch(parse_values(lines[-1],n),error=function(e)NULL)
    if(is.null(parsed)||!setequal(parsed$seen,values))result$status<-'unknown' else result$value<-parsed$value
  }
  result
}

constant_matrix <- function(case,closure=FALSE) {
  N<-vapply(case$ind,nrow,integer(1));T<-nrow(case$group);cursor<-0L
  alloc<-function(n){v<-seq.int(cursor+1L,cursor+n);cursor<<-cursor+n;v}
  v<-lapply(N+T,alloc);lambda<-lapply(N,alloc);c0<-lapply(rep(T,2),alloc)
  h<-lapply(1:2,function(m)base::matrix(alloc(T*2),T,2,byrow=TRUE));kappa<-alloc(T)
  rows<-list(); add<-function(index,a,b=Q(0),sense='<=',kind='regular') {
    rows[[length(rows)+1L]]<<-list(index=index,a=Q(a),b=Q(b),sense=sense,kind=kind)
  }
  for(m in 1:2) {
    bundles<-rbind(case$ind[[m]],case$group);D<-costs(case$ind[[m]],bundles)-case$e[[m]]
    for(s in seq_len(N[m])) for(r in seq_len(N[m]+T)) add(c(v[[m]][r],v[[m]][s],lambda[[m]][s]),c(Q(1),Q(-1),-D[s,r]))
    for(t in seq_len(T)) for(r in seq_len(N[m]+T)) add(c(v[[m]][r],c0[[m]][t],h[[m]][t,]),c(Q(1),Q(-1),-Q(c(bundles$x[r],bundles$y[r]))/3000))
  }
  for(t in seq_len(T)) {
    g<-case$group[t,];p<-Q(c(g$iy,g$ix))*3000/Q(g$x*g$iy+g$y*g$ix)
    for(l in 1:2) add(c(h[[1]][t,l],h[[2]][t,l],kappa[t]),c(Q(1),Q(1),-p[l]),sense='=')
  }
  positive<-c(unlist(lambda),unlist(h),kappa)
  for(j in positive) add(j,Q(-1),Q(if(closure&&!j%in%kappa)0 else -1),kind='positive')
  for(m in 1:2) add(v[[m]][1],Q(1),sense='=')
  group_rows<-lapply(seq_len(T),function(t)list(index=c(c0[[1]][t],c0[[2]][t],v[[1]][N[1]+t],v[[2]][N[2]+t],kappa[t]),a=Q(c(1,1,-1,-1,0)),b=Q(0),sense='<=',kind='budget'))
  list(rows=rows,group_rows=group_rows,n=cursor,N=N,T=T,v=v,lambda=lambda,c=c0,h=h,kappa=kappa)
}
at_eta <- function(model,eta) c(model$rows,lapply(model$group_rows,function(r){r$a[5]<-eta;r}))
matrix_smt <- function(rows) vapply(rows,function(r)paste0('(',r$sense,' ',smt_linear(r$index,r$a),' ',smt_q(r$b),')'),character(1))
check_rows <- function(rows,value){
 nr<-length(rows);lens<-vapply(rows,function(r)length(r$index),integer(1));width<-max(lens)
 coefficients<-do.call(c,lapply(rows,`[[`,'a'));indices<-unlist(lapply(rows,`[[`,'index'))
 padded<-Q(rep(0,nr*width));padded[rep(seq_len(nr),lens)+(sequence(lens)-1L)*nr]<-coefficients*value[indices]
 lhs<-gmp::`%*%`(gmp::matrix(padded,nr,width),gmp::matrix(Q(rep(1,width)),width,1))
 rhs<-do.call(c,lapply(rows,`[[`,'b'));eq<-vapply(rows,function(r)r$sense=='=',logical(1))
 ok<-as.logical(lhs<=rhs);ok[eq]<-as.logical(lhs[eq]==rhs[eq]);ok
}

verify_constant_economic <- function(case,eta,value,map,closure=FALSE) {
  # Independent economic equations, evaluated in vectorized exact arithmetic.
  # This verifier does not read the coefficient matrix or its rows.
  T<-nrow(case$group);N<-vapply(case$ind,nrow,integer(1))
  all_index<-c(unlist(map$v),unlist(map$lambda),unlist(map$c),unlist(map$h),map$kappa)
  if(!identical(sort(as.integer(all_index)),seq_len(map$n)))return(FALSE)
  weak<-value[c(unlist(map$lambda),unlist(map$h))]
  if(any(value[map$kappa]<=0)||if(closure)any(weak<0) else any(weak<=0))return(FALSE)
  for(m in 1:2) {
    obs<-case$ind[[m]];zz<-rbind(obs,case$group);J<-nrow(zz)
    den<-Q(obs$x*obs$iy+obs$y*obs$ix)
    prices<-gmp::matrix(c(Q(obs$iy)/den,Q(obs$ix)/den),N[m],2)
    bundles<-gmp::matrix(Q(c(rbind(zz$x,zz$y))),2,J)
    expenditures<-gmp::`%*%`(prices,bundles)
    rhs<-rep(value[map$v[[m]][seq_len(N[m])]],J)+rep(value[map$lambda[[m]]],J)*(expenditures-case$e[[m]])
    lhs<-rep(value[map$v[[m]]],each=N[m])
    if(any(lhs>rhs))return(FALSE)
    slopes<-gmp::matrix(value[as.vector(map$h[[m]])],T,2)
    bounds<-rep(value[map$c[[m]]],J)+gmp::`%*%`(slopes,bundles)/3000
    if(any(rep(value[map$v[[m]]],each=T)>bounds))return(FALSE)
  }
  g<-case$group;den<-Q(g$x*g$iy+g$y*g$ix)
  p<-gmp::matrix(c(Q(g$iy)*3000/den,Q(g$ix)*3000/den),T,2)
  hs<-gmp::matrix(value[as.vector(map$h[[1]])]+value[as.vector(map$h[[2]])],T,2)
  if(any(hs!=rep(value[map$kappa],2)*p))return(FALSE)
  if(any(value[map$c[[1]]]+value[map$c[[2]]]+value[map$kappa]*Q(eta)>
         value[map$v[[1]][N[1]+seq_len(T)]]+value[map$v[[2]][N[2]+seq_len(T)]]))return(FALSE)
  TRUE
}

check_farkas <- function(rows,n,cert) {
  lhs<-Q(rep(0,n));rhs<-Q(0)
  for(k in seq_along(cert$rows)) {
    r<-rows[[cert$rows[k]]];y<-cert$multipliers[k]
    if(r$sense!='='&&y<0)return(FALSE)
    for(j in seq_along(r$index))lhs[r$index[j]]<-lhs[r$index[j]]+y*r$a[j]
    rhs<-rhs+y*r$b
  }
  all(lhs==0)&&rhs<0
}
constant_test <- function(model,eta,z3,seconds=15) {
  rows<-at_eta(model,Q(eta))
  r<-z3_check(matrix_smt(rows),model$n,z3,seconds)
  if(r$status=='sat') {
    if(!all(check_rows(rows,r$value)))stop('Z3 witness failed exact matrix verification')
    r$verified<-TRUE
  }
  r$method<-'Z3_exact_matrix'
  r
}

varying_model <- function(case) {
  T<-nrow(case$group);N<-vapply(case$ind,nrow,integer(1));cursor<-0L
  alloc<-function(n){v<-seq.int(cursor+1L,cursor+n);cursor<<-cursor+n;v}
  qi<-base::matrix(alloc(T*2),T,2,byrow=TRUE);bi<-alloc(T);rank<-lapply(N+T,alloc)
  text<-character();add<-function(x)text<<-c(text,x)
  pp<-lapply(seq_len(T),function(t){g<-case$group[t,];Q(c(g$iy,g$ix))*3000/Q(g$x*g$iy+g$y*g$ix)})
  qq<-lapply(1:2,function(m)lapply(seq_len(T),function(t)if(m==1)paste0('x',qi[t,]) else paste0('(- ',smt_q(pp[[t]]),' x',qi[t,],')')))
  bb<-lapply(1:2,function(m)if(m==1)paste0('x',bi) else paste0('(- ETA x',bi,')'))
  for(m in 1:2)for(t in seq_len(T)) {
    add(paste0('(> ',bb[[m]][t],' 0)'));for(l in 1:2)add(paste0('(> ',qq[[m]][[t]][l],' 0)'))
    g<-case$group[t,];px<-smt_sum(paste0('(* ',qq[[m]][[t]],' ',smt_q(Q(c(g$x,g$y))/3000),')'))
    add(paste0('(<= ',bb[[m]][t],' ',px,')'))
  }
  for(m in 1:2) {
    bundles<-rbind(case$ind[[m]],case$group);D<-costs(case$ind[[m]],bundles)-case$e[[m]]
    # Compare all exact rationals once, rather than extracting GMP scalars in the loop.
    negative<-base::matrix(as.logical(D<0),N[m],N[m]+T)
    zero<-base::matrix(as.logical(D==0),N[m],N[m]+T)
    bundle_xy<-lapply(seq_len(N[m]+T),function(s)smt_q(Q(c(bundles$x[s],bundles$y[s]))/3000))
    add(paste0('(= x',rank[[m]][1],' 0)'))
    for(r in seq_len(N[m]))for(s in seq_len(N[m]+T)) {
      if(negative[r,s])add(paste0('(> x',rank[[m]][r],' x',rank[[m]][s],')'))
      else if(zero[r,s])add(paste0('(>= x',rank[[m]][r],' x',rank[[m]][s],')'))
    }
    for(t in seq_len(T))for(s in seq_len(N[m]+T)) {
      r<-N[m]+t;if(r==s)next
      xy<-bundle_xy[[s]]
      dd<-paste0('(- ',smt_sum(paste0('(* ',qq[[m]][[t]],' ',xy,')')),' ',bb[[m]][t],')')
      add(paste0('(=> (<= ',dd,' 0) (>= x',rank[[m]][r],' x',rank[[m]][s],'))'))
      add(paste0('(=> (< ',dd,' 0) (> x',rank[[m]][r],' x',rank[[m]][s],'))'))
    }
  }
  list(text=text,n=cursor,qi=qi,bi=bi,pp=pp,case=case)
}
verify_varying <- function(model,eta,value) {
  case<-model$case;T<-nrow(case$group);eta<-Q(eta)
  for(m in 1:2) {
    bundles<-rbind(case$ind[[m]],case$group);n<-nrow(bundles)
    D<-gmp::matrix(Q(rep(0,n*n)),n,n);N<-nrow(case$ind[[m]])
    D[seq_len(N),]<-costs(case$ind[[m]],bundles)-case$e[[m]]
    for(t in seq_len(T)) {
      qq<-if(m==1)value[model$qi[t,]] else model$pp[[t]]-value[model$qi[t,]]
      bb<-if(m==1)value[model$bi[t]] else eta-value[model$bi[t]]
      x<-case$group[t,]
      if(any(qq<=0)||bb<=0||bb>sum(qq*Q(c(x$x,x$y))/3000))return(FALSE)
      D[N+t,]<-(qq[1]*Q(bundles$x)+qq[2]*Q(bundles$y))/3000-bb
    }
    if(!garp_cost(D))return(FALSE)
  }
  TRUE
}
varying_test <- function(model,eta,z3,seconds=15) {
  text<-gsub('ETA',smt_q(Q(eta)),model$text,fixed=TRUE)
  result<-z3_check(text,model$n,z3,seconds,values=c(as.vector(model$qi),model$bi))
  if(result$status=='sat') {
    if(!verify_varying(model,eta,result$value))stop('Exact CEIV matrix witness fails independent GARP verification')
    result$verified<-TRUE
  }
  result
}

search_index <- function(test,tolerance=1e-3,lower=0,upper=1) {
  log<-list();witness<-NULL
  check<-function(eta){r<-test(eta);log[[length(log)+1L]]<<-list(eta=eta,status=r$status,seconds=r$seconds,certificate=r$certificate)
    if(r$status=='sat')witness<<-list(eta=eta,value=r$value);r$status}
  status<-check(upper)
  if(status=='sat')return(list(lower=upper,upper=upper,status='exact',log=log,witness=witness))
  if(status=='unknown'&&upper-lower>tolerance) {
    near<-upper-tolerance/2
    if(check(near)=='sat')lower<-near
  }
  while(upper-lower>tolerance) {
    mid<-(lower+upper)/2;status<-check(mid)
    if(status=='sat')lower<-mid else if(status=='unsat')upper<-mid else {
      # Unknown is not a decision. Nearby queries can certify a narrow
      # bracket without forcing a numerically difficult boundary query.
      delta<-min(tolerance/4,(upper-lower)/8)
      oldlo<-lower;oldhi<-upper
      for(probe in c(mid-delta,mid+delta)) {
        s<-check(probe)
        if(s=='sat')lower<-max(lower,probe) else if(s=='unsat')upper<-min(upper,probe)
      }
      if(lower==oldlo&&upper==oldhi)break
    }
  }
  list(lower=lower,upper=upper,status=if(upper-lower<=tolerance)'converged' else 'timeout',log=log,witness=witness)
}
search_constant <- function(model,z3,seconds,tolerance,upper_bound=1,previous=NULL) {
  test<-function(eta)constant_test(model,eta,z3,seconds)
  lower<-if(is.null(previous))0 else previous$lower
  upper<-min(upper_bound,if(is.null(previous))1 else previous$upper)
  logs<-if(is.null(previous))list() else previous$log
  witness<-if(is.null(previous))NULL else previous$witness
  if(upper-lower<=tolerance)return(list(lower=lower,upper=upper,status='converged',log=logs,witness=witness))
  if(upper<1) {
    near<-max(lower,upper-tolerance/2);r<-test(near)
    logs[[length(logs)+1L]]<-list(eta=near,status=r$status,seconds=r$seconds,matrix_type='closure')
    if(r$status=='sat')return(list(lower=near,upper=upper,status='converged',log=logs,witness=list(eta=near,value=r$value)))
  }
  r<-search_index(test,tolerance,lower,upper)
  r$log<-c(logs,r$log)
  if(is.null(r$witness))r$witness<-witness
  r
}

calculate_case <- function(case,z3,seconds,tolerance,previous=NULL) {
  start<-proc.time()[3]
  # A constant weighted sum is one concave utility for the group. A failed
  # group GARP test therefore gives a valid CEIC upper bound, independently
  # of the individual constraints. Verify it rather than trusting a label.
  bound<-1
  if(!is.null(case$meta$ccei_group)) {
    candidate<-min(1,case$meta$ccei_group+1e-12)
    if(candidate<1&&!individual_garp(case$group,Q(candidate)))bound<-candidate
  }
  if(!is.null(previous))bound<-min(bound,previous$varying$upper)
  cc<-if(!is.null(previous)&&previous$constant$upper-previous$constant$lower<=tolerance)previous$constant else search_constant(constant_matrix(case,closure=TRUE),z3,seconds,tolerance,bound,if(is.null(previous))NULL else previous$constant)
  if(is.null(previous)||previous$constant$upper-previous$constant$lower>tolerance) {
    cc$matrix_type<-'closure'
    nold<-if(is.null(previous))0L else length(previous$constant$log)
    for(j in seq_along(cc$log))if(is.null(cc$log[[j]]$matrix_type))cc$log[[j]]$matrix_type<-if(j<=nold && !identical(previous$constant$matrix_type,'closure'))'strict' else 'closure'
  }
  if(!is.null(previous)) {
    cc$upper<-min(cc$upper,previous$constant$upper)
    if(previous$constant$lower>cc$lower){cc$lower<-previous$constant$lower;cc$witness<-previous$constant$witness}
  }
  if(cc$lower==1)cv<-list(lower=1,upper=1,status='exact_by_nesting',log=list(),witness=NULL) else {
    if(!is.null(previous)&&previous$varying$upper-previous$varying$lower<=tolerance)cv<-previous$varying else {
      model<-varying_model(case)
      lo<-max(cc$lower,if(is.null(previous))0 else previous$varying$lower)
      hi<-if(is.null(previous))1 else previous$varying$upper
      cv<-search_index(function(eta)varying_test(model,eta,z3,seconds),tolerance,lower=lo,upper=hi)
      if(is.null(cv$witness)&&!is.null(previous))cv$witness<-previous$varying$witness
    }
  }
  # Nesting also supplies an upper bound for an unresolved CEIC calculation.
  cc$upper<-min(cc$upper,cv$upper)
  cv$lower<-max(cv$lower,cc$lower)
  if(cc$upper-cc$lower<=tolerance&&cc$status=='timeout')cc$status<-'converged_by_nesting'
  if(cv$upper-cv$lower<=tolerance&&cv$status=='timeout')cv$status<-'converged_by_nesting'
  if(cc$lower>cv$upper)stop('Nesting violation')
  row<-case$meta
  for(label in c('CEIC','CEIV')) {
    r<-if(label=='CEIC')cc else cv
    row[[label]]<-if(r$upper-r$lower<=tolerance)(r$lower+r$upper)/2 else NA_real_
    row[[paste0(label,'_lower')]]<-r$lower;row[[paste0(label,'_upper')]]<-r$upper;row[[paste0(label,'_status')]]<-r$status
  }
  row$seconds<-unname(proc.time()[3]-start)
  list(row=row,constant=cc,varying=cv)
}

main <- function(args=commandArgs(trailingOnly=TRUE)) {
  arg<-function(key,default=NULL){i<-match(key,args);if(is.na(i))default else args[i+1L]}
  if('--help'%in%args){cat('Rscript collective_indices.R [--root PACKAGE_FOLDER] [--z3 Z3_EXECUTABLE] [--workers 6] [--timeout 15] [--tolerance 0.001] [--retry-unresolved] [--midpoint-unresolved] [--output FOLDER]\n');return(invisible(NULL))}
  root<-normalizePath(arg('--root',.collective_root),mustWork=TRUE);out<-arg('--output',file.path(root,'results/collective_indices'))
  z3path<-arg('--z3',Sys.getenv('Z3_BINARY',unname(Sys.which('z3'))))
  if(!nzchar(z3path)||!file.exists(z3path))stop('Z3 executable not found. Set --z3 /path/to/z3 or Z3_BINARY. See README_collective_indices.md.')
  z3<-normalizePath(z3path,mustWork=TRUE);seconds<-as.numeric(arg('--timeout','15'));tolerance<-as.numeric(arg('--tolerance','0.001'));workers<-as.integer(arg('--workers','6'));limit<-as.integer(arg('--limit','0'))
  stopifnot(is.finite(seconds),seconds>0,is.finite(tolerance),tolerance>0,tolerance<1,workers>=1,limit>=0)
  dir.create(out,recursive=TRUE,showWarnings=FALSE);checkdir<-file.path(out,'checkpoints');dir.create(checkdir,showWarnings=FALSE)
  epsilon<-arg('--epsilon','1/1000000');sources<-file.path(root,'data',c('panel_group.dta','panel_final.dta','panel_individual.dta','base_raw.dta','end_raw.dta'))
  hashes<-as.list(tools::md5sum(sources));names(hashes)<-basename(names(hashes))
  fingerprint<-list(md5=hashes,epsilon=epsilon,tolerance=tolerance,version='R-1.0')
  config<-file.path(out,'configuration.rds')
  if(file.exists(config)) {
    old<-readRDS(config);names(old$md5)<-basename(names(old$md5))
    old$tolerance<-tolerance
    if(!identical(old,fingerprint))stop('Output folder contains different input data or individual calibration')
  }
  atomic_write(config,function(p)saveRDS(fingerprint,p))
  cache<-file.path(out,'prepared_cases.rds')
  if(file.exists(cache))cases<-readRDS(cache) else {cases<-load_cases(root,Q(epsilon));atomic_write(cache,function(p)saveRDS(cases,p))}
  keyfile<-arg('--keys')
  if(!is.null(keyfile)) {
    keys<-readLines(keyfile,warn=FALSE);keys<-unique(keys[nzchar(keys)])
    positions<-match(keys,vapply(cases,function(c)c$meta$group_wave_id,character(1)))
    if(anyNA(positions))stop('Unknown group-wave in --keys file')
    cases<-cases[positions]
  }
  if(limit>0)cases<-head(cases,limit)
  midpoint_unresolved<-('--midpoint-unresolved'%in%args)
  finalize_row<-function(result) {
    for(label in c('CEIC','CEIV')) {
      r<-if(label=='CEIC')result$constant else result$varying
      if(r$upper-r$lower<=tolerance) {
        result$row[[label]]<-(r$lower+r$upper)/2
        result$row[[paste0(label,'_status')]]<-if(r$lower==r$upper)'exact' else 'converged'
      } else if(midpoint_unresolved) {
        result$row[[label]]<-(r$lower+r$upper)/2
        result$row[[paste0(label,'_status')]]<-'midpoint_unresolved'
      } else {
        result$row[[label]]<-NA_real_
        result$row[[paste0(label,'_status')]]<-'timeout'
      }
    }
    result
  }
  run<-function(k) {
    path<-file.path(checkdir,paste0(cases[[k]]$meta$group_wave_id,'.rds'))
    previous<-if(file.exists(path))readRDS(path) else NULL
    if(!is.null(previous)&&!('--retry'%in%args)) {
      if(!('--retry-unresolved'%in%args)||(previous$constant$upper-previous$constant$lower<=tolerance && previous$varying$upper-previous$varying$lower<=tolerance)) {
        old<-previous;previous<-finalize_row(previous)
        if(!identical(old,previous))atomic_write(path,function(p)saveRDS(previous,p))
        return(previous$row)
      }
    }
    result<-calculate_case(cases[[k]],z3,seconds,tolerance,if('--retry-unresolved'%in%args)previous else NULL)
    result<-finalize_row(result)
    atomic_write(path,function(p)saveRDS(result,p))
    cat(sprintf('%s C=%s V=%s %.1fs\n',result$row$group_wave_id,result$row$CEIC_status,result$row$CEIV_status,result$row$seconds))
    result$row
  }
  results<-list()
  cluster<-NULL
  backend<-arg('--backend',if(.Platform$OS.type=='windows')'psock' else 'fork')
  if(!backend%in%c('psock','fork','serial'))stop('Unknown parallel backend')
  if(.Platform$OS.type=='windows'&&backend=='fork')stop('Use psock or serial on Windows')
  if(backend=='psock'&&workers>1) {
    cluster<-parallel::makePSOCKcluster(workers);on.exit(parallel::stopCluster(cluster),add=TRUE)
    parallel::clusterCall(cluster,function(file)source(file),file.path(root,'programs','collective_indices.R'))
  }
  batch_size<-as.integer(arg('--batch-size',as.character(max(1,length(cases)))))
  for(batch in split(seq_along(cases),ceiling(seq_along(cases)/batch_size))) {
    chunk<-if(!is.null(cluster))parallel::parLapplyLB(cluster,batch,run) else if(backend!='fork')lapply(batch,run) else parallel::mclapply(batch,run,mc.cores=workers,mc.preschedule=FALSE)
    if(any(vapply(chunk,inherits,logical(1),'try-error')))stop('A worker failed; successful checkpoints retained')
    results<-c(results,chunk);df<-do.call(rbind,results)
    if(!('--checkpoints-only'%in%args))atomic_write(file.path(out,'group_indices_progress.csv'),function(p)write.csv(df,p,row.names=FALSE,na=''))
    cat(sprintf('Completed %d/%d pair-waves\n',nrow(df),length(cases)))
  }
  if('--checkpoints-only'%in%args)return(invisible(NULL))
  df<-do.call(rbind,results);df<-df[order(df$group_id,df$post),]
  for(label in c('CEIC','CEIV')) {
    width<-df[[paste0(label,'_upper')]]-df[[paste0(label,'_lower')]]
    df[[paste0(label,'_precision_met')]]<-width<=tolerance
    df[[paste0(label,'_half_interval')]]<-width/2
  }
  front<-c('group_id','post','wave','group_wave_id','member_i_id','member_j_id','CEI','CEIV','CEIC')
  df<-df[,c(front,setdiff(names(df),front))]
  atomic_write(file.path(out,'group_indices.csv'),function(p)write.csv(df,p,row.names=FALSE,na=''))
  atomic_write(file.path(out,'group_indices.dta'),function(p)haven::write_dta(df,p))
  summary<-list(rows=nrow(df),CEIC_status=as.list(table(df$CEIC_status)),CEIV_status=as.list(table(df$CEIV_status)),adjusted_people=sum(df$e_i_adjusted)+sum(df$e_j_adjusted))
  jsonlite::write_json(summary,file.path(out,'summary.json'),pretty=TRUE,auto_unbox=TRUE);print(summary)
  metadata<-list(completed_at=format(Sys.time(),tz='UTC',usetz=TRUE),R=R.version.string,platform=R.version$platform,
    arguments=args,workers=workers,timeout=seconds,tolerance=tolerance,epsilon=epsilon,input_md5=hashes,
    z3_version=system2(z3,'-version',stdout=TRUE),
    solver='Z3 only',arithmetic=Sys.getenv('COLLECTIVE_ARITH_SOLVER','6'),
    packages=as.list(sapply(c('haven','gmp','jsonlite'),function(p)as.character(packageVersion(p)))),
    code_md5=as.list(tools::md5sum(file.path(root,'programs',c('collective_indices.R','summarize_collective_indices.R','test_collective_indices.R')))))
  jsonlite::write_json(metadata,file.path(out,'run_metadata.json'),pretty=TRUE,auto_unbox=TRUE)
  writeLines(capture.output(sessionInfo()),file.path(out,'sessionInfo.txt'))
}
if(sys.nframe()==0L)main()
