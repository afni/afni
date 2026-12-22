#!/usr/bin/env python3
"""Enumerate an exact 64-slot blocked null, independently refitting/tuning models."""
from test_mvpa_regression import *

def inference_corr(truth, prediction, rank=False):
    """Independent zero-information extension; constant truth remains undefined."""
    if len(set(truth))<2:return math.nan
    if len(set(prediction))<2:return 0.
    if rank:
        def ranks(v):return [sum(w<t for w in v)+(sum(w==t for w in v)+1)/2 for t in v]
        truth,prediction=ranks(truth),ranks(prediction)
    a=[v-sum(truth)/len(truth) for v in truth]
    b=[v-sum(prediction)/len(prediction) for v in prediction]
    return dot(a,b)/math.sqrt(dot(a,a)*dot(b,b))

def padded_volume(path, rows):
    """Put two analyzed voxels in a 3x2x1 volume, avoiding AFNI's 1D writer."""
    nifti(path,[row+[0]*4 for row in rows])
    data=bytearray(Path(path).read_bytes())
    struct.pack_into('<3h',data,42,3,2,1)
    Path(path).write_bytes(data)

def check_background(path, nout, permutations=True):
    """Read padded voxels at the NIfTI data offset, including AFNI extensions."""
    data=Path(path).read_bytes();dims=struct.unpack_from('<8h',data,40)
    assert struct.unpack_from('<h',data,70)[0]==16
    nvox=math.prod(dims[1:4]);nbrick=max(1,dims[4])*max(1,dims[5])
    assert nvox==6 and nbrick==(21 if permutations else 13)*nout+3
    offset=int(struct.unpack_from('<f',data,108)[0])
    values=struct.unpack_from(f'<{nvox*nbrick}f',data,offset)
    probability={7*nout+8*o+k for o in range(nout) for k in (2,4,5)} if permutations else set()
    for b in range(nbrick):
        for v in range(2,nvox):
            assert values[b*nvox+v]==(1 if b in probability else 0),(path,b,v,values[b*nvox+v])
    for o in range(nout if permutations else 0):
        for p,z in [(2,3),(5,6)]:
            for v in range(nvox):
                check_z_display(values[(7*nout+8*o+p)*nvox+v],values[(7*nout+8*o+z)*nvox+v])
    # 2026-12-08: Appended metric masks are binary; the final mask is their
    # strict AND across metrics and responses, including outside the mask.
    start=(15 if permutations else 7)*nout+2
    for v in range(nvox):
        masks=[values[b*nvox+v] for b in range(start,nbrick-1)]
        assert all(value in (0,1) for value in masks)
        assert values[(nbrick-1)*nvox+v]==int(all(masks))
    return [values[b*nvox:(b+1)*nvox] for b in range(nbrick)]

with tempfile.TemporaryDirectory(prefix='mvpa-reg-null-') as folder:
    os.chdir(folder);rng=random.Random(31);n=12
    x=[[f32(rng.gauss(0,1)),f32(rng.gauss(0,1))] for _ in range(n)]
    y=[[f32(2*row[0]+rng.gauss(0,.5)),f32(row[1]-row[0]+rng.gauss(0,.5))] for row in x]
    z=[f32(v) for v in range(n//2) for _ in range(2)];groups=[i//2 for i in range(n)];train=list(range(8));test=list(range(8,12))
    padded_volume('x.nii',x);padded_volume('y.nii',y);padded_volume('mask.nii',[[1,1]])
    # One error of one float32 subnormal unit in 12 predictions. Both
    # positive averages round to zero in maps but remain defined in text.
    tiny=2.**-149
    padded_volume('flat.nii',[[0,0]]*n)
    Path('tiny.1D').write_text('Subj Sample Run Y InputFile\n'+''.join(
        f's0 t{i} r{groups[i]} {tiny if i==0 else 0} flat.nii[{i}]\n' for i in range(n)))
    for permutations in (False,True):
        prefix=f'tiny_{permutations}.nii'
        options=['-nperm','5','-permute_within','Run'] if permutations else []
        run(['-mode','decode','-method','ridge','-dataTable','@tiny.1D','-target_columns','Y',
             '-cv_column','Run','-metric','MAE','-mask','mask.nii','-prefix',prefix]+options)
        row=read(prefix+'.continuous.1D')[0]
        assert int(row['NValid'])==1
        for key,expected in [('SCORE',tiny/n),('MAE',tiny/n),('RMSE',tiny/math.sqrt(n))]:
            assert math.isclose(float(row[key]),expected,rel_tol=1e-8),(key,row)
        bricks=check_background(prefix,1,permutations)
        start=17 if permutations else 9
        for k in (0,4,5):
            assert bricks[k][:2]==bricks[start+k][:2]==(0.,0.)
        if permutations:
            inf=read(prefix+'.inference.1D')[0]
            assert float(inf['NNULL_VALID'])==0 and math.isnan(float(inf['SCORE']))
            assert all(float(inf[k])==1 for k in ('PVAL','QVAL','PFWE'))
    print('PASS positive errors below float32 map range retain text precision')
    Path('groups.1D').write_text('Group Column\ng0 X0\ng1 X1\n');Path('penalties.1D').write_text('g0 g1\n.2 3\n4 .1\n1 1\n')
    for method,(options,params) in METHODS.items():
        encoding=method=='banded_ridge'
        if method=='pls':options=['-pls_components_grid','1,2'];params=[1,2]
        Path('data.1D').write_text('Subj Sample Run Block Split Motion X0 X1 Y0 Y1 InputFile\n'+''.join(
            f's0 t{i} r{groups[i]} b{groups[i]} '+('train' if i<8 else 'test')+f' {z[i]:.17g} '+' '.join(f'{v:.17g}' for v in x[i]+y[i])+f' {"y.nii" if encoding else "x.nii"}[{i}]\n' for i in range(n)))
        base=['-mode','encode' if encoding else 'decode','-method',method,'-dataTable','@data.1D','-design_columns' if encoding else '-target_columns',
              'X0,X1' if encoding else 'Y0,Y1','-partition_column','Split','-inner_cv_column','Run','-mask','mask.nii',
              '-reg_tol','1e-9','-reg_max_iter','50000','-nuisance_columns','Motion']+options+(['-score','pattern'] if encoding else [])
        nulls={metric:[] for metric in ['MAE','RMSE','pearson']}
        for swaps in itertools.product([0,1],repeat=6):
            perm=[i^swaps[i//2] for i in range(n)];px=[x[i] for i in perm] if encoding else x;py=y if encoding else [y[i] for i in perm]
            candidates=[]
            for param in params:
                truth=[];pred=[];baseline=[]
                for group in range(4):
                    tr=[i for i in train if groups[i]!=group];te=[i for i in train if groups[i]==group]
                    xx=preprocess(px,tr,z=z);model,_=fit(method,[xx[i] for i in tr],[py[i] for i in tr],param)
                    truth += [py[i] for i in te];pred += model([xx[i] for i in te]);baseline += [mean([py[i] for i in tr])]*len(te)
                candidates.append(loss(truth,pred,baseline,'normalized_mse'))
            chosen=min(range(len(params)),key=lambda i:candidates[i]);xx=preprocess(px,train,z=z);model,_=fit(method,[xx[i] for i in train],[py[i] for i in train],params[chosen]);prediction=model([xx[i] for i in test])
            for metric in nulls:
                values=[]
                for o in range(2):
                    truth=[py[i][o] for i in test];pr=[row[o] for row in prediction];errors=[a-b for a,b in zip(truth,pr)]
                    if metric=='MAE':v=sum(map(abs,errors))/len(errors)
                    elif metric=='RMSE':v=math.sqrt(dot(errors,errors)/len(errors))
                    else:
                        v=inference_corr(truth,pr)
                    values.append(v)
                nulls[metric].append([sum(values)/len(values)] if encoding else values)
        for metric,values in nulls.items():
            tag=method+'_'+metric+'.nii'
            run(base+['-metric',metric,'-nperm','999','-permute_within','Block','-prefix',tag,'-save_predictions',tag+'.pred'])
            check_background(tag,1 if encoding else 2)
            if encoding:
                voxel=base[:];voxel[voxel.index('-score')+1]='voxel'
                run(voxel+['-metric',metric,'-nperm','999','-permute_within','Block','-prefix','voxel_'+tag])
                check_background('voxel_'+tag,1)
            run(base+['-metric',metric,'-prefix',tag+'_observed','-save_predictions',tag+'_observed.pred'])
            for suffix in ['pred','regression.1D','regression_candidates.1D']+(['sparse_features.1D'] if method=='elastic_net' else ['group_contributions.1D'] if encoding else []):
                assert read(tag+'.'+suffix)==read(tag+'_observed.'+suffix)
            for o,row in enumerate(read(tag+'.inference.1D')):
                scores=[v[o] for v in values];observed=scores[0];finite=[v for v in scores if math.isfinite(v)]
                assert len(finite)==64
                count=sum(v>=observed-1e-7 if metric=='pearson' else v<=observed+1e-7 for v in scores)
                close(row['SCORE'],observed);close(row['NULL_MEAN'],sum(finite)/len(finite));close(row['PVAL'],count/64)
                # 2026-12-08: Omitting observed slot zero makes the directed
                # contrast 64/63 times the documented identity-inclusive effect.
                direction=1 if metric=='pearson' else -1
                contrast=direction*(observed-sum(scores[1:])/63)
                close(row['ABOVE_NULL'],contrast*63/64)
                close(row['PFWE'],row['PVAL']);assert int(float(row['NPERM']))==64
                check_z_display(row['PVAL'],row['ZSCR']);check_z_display(row['PFWE'],row['ZFWE'])
        print('PASS exact 64-slot refit/tune null, both score tails:',method)

    # Pearson is undefined for a constant target: preserve neutral inference
    # both in the audit and in the analyzed voxels, as well as the background.
    Path('constant.1D').write_text('Subj Sample Run Split Y InputFile\n'+''.join(
        f's0 t{i} r{groups[i]} '+('train' if i<8 else 'test')+f' 7 x.nii[{i}]\n' for i in range(n)))
    constant_args=['-mode','decode','-method','ridge','-dataTable','@constant.1D','-target_columns','Y',
                   '-partition_column','Split','-mask','mask.nii']
    # 2026-12-08: Constant truth yields valid perfect errors but undefined
    # correlations/CVR2. Test both primary metrics and both output layouts.
    for primary in ('pearson','RMSE'):
        for permutations in (False,True):
            prefix=f'constant_{primary}_{permutations}.nii'
            options=['-nperm','5','-permute_within','Run'] if permutations else []
            message=run(constant_args+['-metric',primary,'-prefix',prefix]+options)
            bricks=check_background(prefix,1,permutations)
            start=17 if permutations else 9
            expected=[int(primary=='RMSE'),0,0,0,1,1]
            for v in (0,1):
                assert [bricks[start+k][v] for k in range(6)]==expected
                assert bricks[4][v]==bricks[5][v]==bricks[-1][v]==0
                assert bricks[6][v]==int(primary=='RMSE')
            assert 'VALID_PEARSON_Y=0' in message
    run(constant_args+['-metric','pearson','-nperm','5','-permute_within','Run','-prefix','constant.nii'])
    for row in read('constant.nii.inference.1D'):
        assert all(float(row[k])==1 for k in ('PVAL','QVAL','PFWE'))
        assert all(float(row[k])==0 for k in ('ZSCR','ZFWE'))
    print('PASS undefined observed Pearson retains neutral z display')

    # Exact sparse-model family: two informative responses, two constant truths,
    # and one varying response for which the lasso always selects zero features.
    # Compare all 64 synchronized slots, including identity, with a separate
    # active-set fit. This checks the FWE maximum and BH denominator together.
    rng=random.Random(71);design=[[-1.] if i%2==0 else [1.] for i in range(n)]
    neural=[[f32(1.5*design[i][0]+rng.gauss(0,.25)),
             f32(.6*design[i][0]+rng.gauss(0,.4)),7.,0.,f32(.01*design[i][0]),0.] for i in range(n)]
    for i in test:
        neural[i][0]=design[i][0]
        neural[i][1]=[-1.,.5,-.5,1.][i-8]
    nifti('sparse.nii',neural);nifti('family.nii',[[1,2,3,4,5,0]])
    for path in ('sparse.nii','family.nii'):
        data=bytearray(Path(path).read_bytes());struct.pack_into('<3h',data,42,3,2,1);Path(path).write_bytes(data)
    Path('sparse.1D').write_text('Subj Sample Run Split X InputFile\n'+''.join(
        f's0 t{i} r{groups[i]} '+('train' if i<8 else 'test')+f' {design[i][0]} sparse.nii[{i}]\n' for i in range(n)))
    base=['-mode','encode','-method','elastic_net','-enet_alpha','.2','-enet_l1_ratio','1',
          '-dataTable','@sparse.1D','-design_columns','X','-partition_column','Split',
          '-mask','family.nii','-score','voxel','-nperm','999','-permute_within','Run',
          '-reg_tol','1e-10','-reg_max_iter','50000']
    for metric in ('pearson','spearman','cross_validated_r2'):
        nulls=[];constant_predictions=0
        for swaps in itertools.product([0,1],repeat=6):
            px=[design[i^swaps[i//2]] for i in range(n)];xx=preprocess(px,train)
            model,_=fit('elastic_net',[xx[i] for i in train],[neural[i][:5] for i in train],(.2,1))
            prediction=model([xx[i] for i in test]);scores=[]
            for o in range(5):
                truth=[neural[i][o] for i in test];pred=[row[o] for row in prediction]
                if o<2 and len(set(pred))==1:constant_predictions+=1
                if metric=='cross_validated_r2':
                    baseline=sum(neural[i][o] for i in train)/len(train)
                    den=sum((v-baseline)**2 for v in truth)
                    score=1-sum((v-w)**2 for v,w in zip(truth,pred))/den if den else math.nan
                else:score=inference_corr(truth,pred,metric=='spearman')
                scores.append(f32(score))
            nulls.append(scores)
        assert constant_predictions>0
        valid=[o for o in range(5) if all(math.isfinite(slot[o]) for slot in nulls)]
        assert valid==[0,1,4]
        expected_p=[sum(slot[o]>=nulls[0][o] for slot in nulls)/64 for o in valid]
        expected_fwe=[sum(max(slot[j] for j in valid)>=nulls[0][o] for slot in nulls)/64 for o in valid]
        order=sorted(range(len(valid)),key=lambda i:expected_p[i]);expected_q=[1.]*len(valid);qmin=1.
        for rank in range(len(order),0,-1):
            j=order[rank-1];qmin=min(qmin,expected_p[j]*len(valid)/rank);expected_q[j]=qmin
        assert any(0<q<1 for q in expected_q)  # Including the two excluded p=1 units would inflate BH.
        prefix='sparse_'+metric+'.nii'
        run(base+['-metric',metric,'-prefix',prefix],workers=1)
        run(base+['-metric',metric,'-prefix','parallel_'+prefix],workers=2)
        rows=read(prefix+'.inference.1D')
        assert rows==read('parallel_'+prefix+'.inference.1D')
        for j,o in enumerate(valid):
            row=rows[o];assert int(float(row['NNULL_VALID']))==64
            close(row['SCORE'],nulls[0][o]);close(row['NULL_MEAN'],sum(slot[o] for slot in nulls)/64)
            close(row['PVAL'],expected_p[j]);close(row['PFWE'],expected_fwe[j]);close(row['QVAL'],expected_q[j])
            check_z_display(row['PVAL'],row['ZSCR']);check_z_display(row['PFWE'],row['ZFWE'])
        for o in (2,3):
            assert int(float(rows[o]['NNULL_VALID']))==0
            assert all(float(rows[o][k])==1 for k in ('PVAL','QVAL','PFWE'))
            assert all(float(rows[o][k])==0 for k in ('ZSCR','ZFWE'))
        # Read the stored maps, not only the text audit. Five analyzed units
        # followed by a background voxel; all have the same probability contract.
        data=Path(prefix).read_bytes();offset=int(struct.unpack_from('<f',data,108)[0])
        maps=struct.unpack_from('<102f',data,offset)
        for o,row in enumerate(rows):
            for brick,key in [(9,'PVAL'),(10,'ZSCR'),(11,'QVAL'),(12,'PFWE'),(13,'ZFWE'),(14,'NNULL_VALID')]:
                close(maps[brick*6+o],row[key])
        for brick in (9,11,12):assert maps[brick*6+5]==1
        if metric!='cross_validated_r2':
            assert float(rows[4]['SCORE'])==0 and float(rows[4]['PVAL'])==1
            raw=read(prefix+'.continuous.1D')
            assert math.isnan(float(raw[4]['SCORE']))  # Descriptive correlation stays undefined.
        if metric=='spearman':
            # One pattern includes defined correlations, zero-information
            # predictions and constant truth. Zero scores must enter its mean.
            data=bytearray(Path('family.nii').read_bytes())
            struct.pack_into('<6f',data,352,1,1,1,1,1,0);Path('pattern_family.nii').write_bytes(data)
            pattern=base[:];pattern[pattern.index('-mask')+1]='pattern_family.nii';pattern[pattern.index('-score')+1]='pattern'
            run(pattern+['-metric',metric,'-prefix','pattern_sparse'])
            row=read('pattern_sparse.inference.1D')[0]
            scores=[sum(slot[o] for o in valid)/len(valid) for slot in nulls]
            p=sum(v>=scores[0]-1e-7 for v in scores)/64
            close(row['SCORE'],scores[0]);close(row['NULL_MEAN'],sum(scores)/64)
            for key in ('PVAL','QVAL','PFWE'):close(row[key],p)
            assert int(float(row['NNULL_VALID']))==64
            assert float(read('pattern_sparse.continuous.1D')[0]['SCORE'])>float(row['SCORE'])
        print('PASS exact sparse null scores, max-stat FWE, masked BH, workers:',metric)

    # Encoding errors: a one-predictor ridge oracle gives all 64 raw nulls.
    # Rank each location separately (inclusive ties), then use synchronized
    # min-p across locations. Constant zero-error locations must not dominate.
    # Binary unit changes are exact in float, so PFWE must be unchanged.
    error_nulls={metric:[] for metric in ('MAE','RMSE')}
    for swaps in itertools.product([0,1],repeat=6):
        px=[design[i^swaps[i//2]][0] for i in range(n)]
        means=[sum(neural[i][o] for i in train)/8 for o in range(5)]
        slopes=[sum(px[i]*(neural[i][o]-means[o]) for i in train)/9 for o in range(5)]
        errors=[[neural[i][o]-f32(means[o]+px[i]*slopes[o]) for i in test] for o in range(5)]
        error_nulls['MAE'].append([f32(sum(map(abs,e))/4) for e in errors])
        error_nulls['RMSE'].append([f32(math.sqrt(dot(e,e)/4)) for e in errors])
    unit_scales=[2.**20,2.**-20,1.,1.,2.**-40,1.]
    nifti('rescaled.nii',[[f32(v*s) for v,s in zip(row,unit_scales)] for row in neural])
    data=bytearray(Path('rescaled.nii').read_bytes());struct.pack_into('<3h',data,42,3,2,1);Path('rescaled.nii').write_bytes(data)
    Path('rescaled.1D').write_text(Path('sparse.1D').read_text().replace('sparse.nii','rescaled.nii'))
    base=['-mode','encode','-method','ridge','-design_columns','X','-partition_column','Split',
          '-mask','family.nii','-score','voxel','-scale','none','-lambda','1',
          '-nperm','999','-permute_within','Run']
    for metric,slots in error_nulls.items():
        local_p=[[sum(other[o]<=slot[o] for other in slots)/64 for o in range(5)] for slot in slots]
        minima=[min(p) for p in local_p]
        fwe=[sum(v<=local_p[0][o] for v in minima)/64 for o in range(5)]
        assert any(p<1 for p in fwe)  # The old raw-error FWE was 1 everywhere.
        for scaled,workers in [(False,1),(False,2),(True,1)]:
            prefix=f'error_{metric}_{scaled}_{workers}.nii'
            run(base+['-dataTable','@rescaled.1D' if scaled else '@sparse.1D','-metric',metric,'-prefix',prefix],workers=workers)
            rows=read(prefix+'.inference.1D')
            for o,row in enumerate(rows):
                scale=unit_scales[o] if scaled else 1
                close(row['SCORE'],slots[0][o]*scale);close(float(row['NULL_MEAN'])/scale,sum(slot[o] for slot in slots)/64)
                close(row['PVAL'],local_p[0][o]);close(row['PFWE'],fwe[o])
                assert float(row['PFWE'])>=float(row['PVAL'])
                check_z_display(row['PFWE'],row['ZFWE'])
                assert int(float(row['NNULL_VALID']))==64
            assert 'FWE_method=permutation_min_p' in Path(prefix+'.inference.1D').read_text()
            if not scaled and workers==1:reference=rows
            elif not scaled:assert rows==reference
            else:
                for row,ref in zip(rows,reference):
                    for key in ('PVAL','QVAL','PFWE','ZSCR','ZFWE'):assert row[key]==ref[key]
            data=Path(prefix).read_bytes();offset=int(struct.unpack_from('<f',data,108)[0]);maps=struct.unpack_from('<102f',data,offset)
            for o in range(5):close(maps[12*6+o],fwe[o])
        print('PASS exact min-p FWE, ties, constant locations, units and workers:',metric)
