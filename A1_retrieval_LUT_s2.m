clc
clear


% total_folders = {'.\2_result\Grafenfeld_2022\', '.\2_result\Grafenfeld_2022\'};
total_folders = {'.\2_result\phenet_2026\phenet_2026-04-22\'};
for folderi=1:length(total_folders)

    folder = total_folders{folderi};
      
    fn = [folder, 'A1_retrieval_LUT.mat'];
    load(fn, 'LCC_mea', 'LAI_mea', 'LMA_mea', 'ref_mea', 'R', 'info')


    b_red = ref_mea(:, :, 3);
    b_nir = ref_mea(:, :, 7);
    ndvi = (b_nir-b_red)./(b_nir+b_red);
    min_ref_mea = min(ref_mea, [], 3);
    idx = find(ndvi < 0.2 | min_ref_mea < 0.005);
    ndvi(idx) = nan;
    LMA_mea(idx) = nan;
    LCC_mea(idx) = nan;
    LAI_mea(idx) = nan;


    outfn = [folder, 'A1_NDVI.tif'];
    geotiffwrite(outfn, ndvi, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)

    outfn = [folder, 'A1_LAI.tif'];
    geotiffwrite(outfn, LAI_mea, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)

    outfn = [folder, 'A1_LCC.tif'];
    geotiffwrite(outfn, LCC_mea, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)

    outfn = [folder, 'A1_LMA.tif'];
    geotiffwrite(outfn, LMA_mea, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)

    



    N_mass = 2.31*LCC_mea./LMA_mea + 0.0071;
    Biomass = LMA_mea.*LAI_mea/1000;
    
    LMA_mea = 50; %重要参数
    N_mass2 = 2.31*LCC_mea./LMA_mea + 0.0071;
    Biomass2 = LMA_mea.*LAI_mea/1000;
    
    
    outfn = [folder, 'A1_Biomass.tif'];
    geotiffwrite(outfn, Biomass, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)
    
    outfn = [folder, 'A1_N_mass.tif'];
    geotiffwrite(outfn, N_mass, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)
    
    outfn = [folder, 'A1_Biomass2.tif'];
    geotiffwrite(outfn, Biomass2, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)
    
    outfn = [folder, 'A1_N_mass2.tif'];
    geotiffwrite(outfn, N_mass2, R, 'GeoKeyDirectoryTag', info.GeoTIFFTags.GeoKeyDirectoryTag)

    
end


