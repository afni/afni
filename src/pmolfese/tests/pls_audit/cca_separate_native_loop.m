function cca_separate_native_loop(input_path, output_path, reference_dir)
% Validate C1 against the COMPLETE unmodified PermCCA permutation loop.
% Feed raw feature blocks, independently fitted nuisance/PCA preprocessing,
% one residual basis and explicit maps through its public API. No canonical
% coefficients or sequential tails are imported from Python/C.
% This bridge tests an equivalent one-sided part-CCA call, not upstream's
% default two-sided random stream or its own implicit-intercept Huh-Jhun basis.
protocol=jsondecode(fileread(fullfile(fileparts(mfilename('fullpath')), ...
    'cca_separate_method_protocol.json')));
reference=char(java.io.File(fullfile(reference_dir,'permcca.m')).getCanonicalPath());
source_sha=sha256(reference);
assert(strcmp(source_sha,protocol.external_sha256),'Pinned PermCCA source changed');
addpath(fileparts(reference));
assert(strcmp(which('permcca'),reference),'Another permcca shadows the pinned reference');
input=load(input_path);results=cell(size(input.fixtures));
rng(1,'twister');
for i=1:numel(input.fixtures)
    f=input.fixtures{i};n=size(f.X,1);np=size(f.Pset,2);k=numel(f.rho);
    [xr,rx,dx]=reduce(f.X,f.Zx,f.px,f.rx);
    [~,yf,dy]=reduce(f.Y,f.Zy,f.py,f.ry);
    close(f.Qx*f.Qx',eye(n)-dx*pinv(dx),[f.name ': X projector']);
    close(f.Qy*f.Qy',eye(n)-dy*pinv(dy),[f.name ': Y projector']);
    close(f.Qx*(f.Qx'*xr),rx,[f.name ': X residual']);
    z=f.Zx;
    % A nonempty constant placeholder enters upstream's semiortho branch;
    % upstream center() removes it, making Rz=I. Sel=Qx still removes the mean.
    if isempty(z),z=ones(n,1);end
    zc=z-mean(z,1);zc(:,sum(diff(z,1,1).^2,1)==0)=[];
    rz=eye(n)-zc*pinv(zc);
    qb=rz*f.Qx*sqrtm(inv(f.Qx'*rz*f.Qx));
    close(qb,f.Qx,[f.name ': public Sel bridge']);
    % One full call: initial CCA, coefficient completion, every sequential
    % permutation refit, counts and closure all execute inside upstream code.
    evalc('[closed,r,a,b]=permcca(xr,yf,np,z,[],f.Qx,false,double(f.Pset));');
    close(r(:),f.rho(:),[f.name ': roots']);
    assert(isequal(closed(:),f.pfwer(:)),[f.name ': full native-loop closure']);
    ac=[a null(a')];bc=[b null(b')];
    statistics=zeros(np,k);raw=zeros(k,1);counts=zeros(k,1);
    for j=1:k
        tx=xr*ac(:,j:end);ty=yf*bc(:,j:end);
        % The first hypothesis has no closure masking. Rerun the complete
        % upstream loop on its own initial tail to expose each raw p/count.
        evalc('tailp=permcca(tx,ty,np,z,[],f.Qx,false,double(f.Pset));');
        raw(j)=tailp(1);counts(j)=round(raw(j)*np);
        coords=qb'*tx;
        for ip=1:np
            xx=qb*coords(double(f.Pset(:,ip)),:);
            % Extra fit-only check of each statistic, using upstream's own
            % initial coefficients. This supplements, never replaces, the
            % full native-loop comparisons above.
            tail_roots=[];
            evalc('[~,tail_roots]=permcca(xx,ty,1);');
            statistics(ip,j)=-sum(log1p(-tail_roots.^2));
        end
    end
    close(statistics,f.statistics,[f.name ': statistics']);
    assert(isequal(counts(:),double(f.count(:))),[f.name ': native raw counts']);
    assert(isequal(raw(:),f.p(:)),[f.name ': native raw p']);
    assert(isequal(cummax(raw(:)),closed(:)),[f.name ': native closure consistency']);
    % The continuous fixtures must not need AFNI's 64*eps inclusive tie policy
    % to reconcile upstream's strict >= comparison with the intended counts.
    tolerant=sum(statistics >= statistics(1,:)-64*eps*max(statistics,statistics(1,:)),1);
    assert(isequal(tolerant(:),counts(:)),[f.name ': tie-policy boundary']);
    results{i}=struct('name',f.name,'passed',true,'dx',size(f.Qx,2),'dy',size(f.Qy,2), ...
        'arrangements',np,'statistics',numel(statistics), ...
        'max_statistic_error',max(abs(statistics(:)-f.statistics(:))), ...
        'native_raw_counts',counts,'native_closed_p',closed(:));
    fprintf('PASS complete native PermCCA loop: %s\n',f.name);
end
assert(strcmp(sha256(reference),source_sha),'External source changed during audit');
report=struct('protocol',protocol.protocol,'version',version,'reference_path',reference, ...
    'external_commit',protocol.external_commit,'external_sha256',source_sha, ...
    'unmodified',true,'complete_native_one_sided_loop',true, ...
    'two_explicit_bases_in_single_Sel',false,'default_two_sided_stream',false, ...
    'production_inference',false,'calibration_run',false,'results',{results});
fid=fopen(output_path,'w');assert(fid>=0);closer=onCleanup(@() fclose(fid));
fprintf(fid,'%s\n',jsonencode(report));
end

function [raw_reduced,residual_reduced,d] = reduce(raw,z,cap,expected_rank)
% Independent MATLAB nuisance/PCA preparation from raw finite input matrices.
n=size(raw,1);zc=z-mean(z,1);scale=sqrt(sum(zc.^2,1));scale(scale==0)=1;
d=[ones(n,1)/sqrt(n),zc./scale];
residual=raw-d*(pinv(d,1e-10*norm(d,2))*raw);
[~,s,v]=svd(residual,'econ');s=diag(s);r=sum(s>1e-10*s(1));
if cap,r=min(r,cap);end
assert(r==expected_rank,'Retained support differs');
raw_reduced=raw*v(:,1:r);residual_reduced=residual*v(:,1:r);
end

function close(a,b,description)
assert(isequal(size(a),size(b)),description);
assert(all(isfinite(a(:))) && all(isfinite(b(:))),description);
assert(all(abs(a(:)-b(:))<=1e-10+1e-9*abs(b(:))),description);
end

function out = sha256(path)
fid=fopen(path,'rb');assert(fid>=0);data=fread(fid,Inf,'*uint8');fclose(fid);
digest=java.security.MessageDigest.getInstance('SHA-256');digest.update(data);
out=lower(reshape(dec2hex(typecast(digest.digest(),'uint8'),2)',1,[]));
end
