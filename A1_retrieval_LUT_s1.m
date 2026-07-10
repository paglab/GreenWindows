% clc
% clear
% 
% fn = ['.\1_data\sentinel2a.sli'];
% fn_hdf = ['.\1_data\sentinel2a.hdr'];
% 
% [data, info]=enviread(fn, fn_hdf);
% 
% wl = 300:2600;
% srf = data([1:10, 12:13], 101:2201);
% 
% load('.\1_data\W1_canopy_simu_s_pro_LAD_berger.mat');
% ref_sim = total_ref*(srf')./sum(srf');
% save('.\1_data\A1_simu.mat', 'ref_sim', 'Cab', 'psoil', 'Cw', ...
%     'Cm', 'N', 'LAI', 'total_tts', 'LIDFa', 'Prot', 'CBC')



load('.\1_data\A1_simu.mat');
ref_sim = ref_sim(:, [2:7 9 11 12]);
ref_sim = ref_sim.*(1 + 0.003*randn(size(ref_sim)));


sqrt_1 = sqrt(sum(ref_sim.^2, 2));
% total_folders = {'.\2_result\2023_D13\', '.\2_result\2023_U3_4\'};
total_folders = {'.\2_result\phenet_2026\phenet_2026-04-22\'};
% total_folders = {'.\2_result\Grafenfeld_2022\', '.\2_result\Grafenfeld_2022\'};

for folderi=1:length(total_folders)
    folder = total_folders{folderi};
    
    band_names = {'B02', 'B03', 'B04', 'B05', 'B06', 'B07', 'B8A', 'B11', 'B12'};
    ref_mea = [];
    
    for bandi=1:length(band_names)
        % 定义输入文件和输出文件路径
        files = dir([folder, '*', band_names{bandi}, '_*.tif']);
        fn = [files(1).folder, '\', files(1).name];
        [data, R] = readgeoraster(fn);
        ref_mea = cat(3, ref_mea, data);
        
    end
    ref_mea = single(ref_mea)/10000 - 0.1;
    
    info = geotiffinfo(fn);
    
    
    sz = size(ref_mea(:, :, 1));
    [LCC_mea, LAI_mea, LMA_mea] = deal(zeros(sz, 'single')+nan);

    for jj=1:sz(1)
        disp(jj)

        temp_ref_mea = squeeze(ref_mea(jj, :, :));
        [temp_LCC_mea, temp_LAI_mea, temp_LMA_mea] = deal(zeros(sz(2), 1, 'single'));
        tic
        sqrt_2 = sqrt(sum(temp_ref_mea.^2, 2));
    
        parfor kk=1:sz(2)
    
            ref0 = temp_ref_mea(kk, :);
            delta = acosd(sum(ref0.*ref_sim, 2)./sqrt_1./sqrt_2(kk));
    
            prc_1 = prctile(delta, 0.1);
            idx_0 = find(delta < prc_1);
    
            temp_LCC_mea(kk) = mean(Cab(idx_0));
            temp_LAI_mea(kk) = mean(LAI(idx_0));
            temp_LMA_mea(kk) = mean(Cm(idx_0));
            
        end
        toc
        LCC_mea(jj, :) = temp_LCC_mea/100;
        LAI_mea(jj, :) = temp_LAI_mea;
        LMA_mea(jj, :) = temp_LMA_mea*10000;
    
    end

    outfn = [folder, 'A1_retrieval_LUT.mat'];
    save(outfn, 'LCC_mea', 'LAI_mea', 'LMA_mea', 'ref_mea', 'R', 'info', '-v7.3')

end



