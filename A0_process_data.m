clc
clear
% 本代码构建裁剪计算区域
%% 


% cd 'C:\OSGeo4W\bin'
% % 2021年Huanfeld边界坐标
% xmin = 695900; % 左边界
% ymin = 5366860; % 下边界
% xmax = 696160; % 右边界
% ymax = 5367320; % 上边界
% outfolder = '.\2_result\Huanfeld\Huanfeld_20210710\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end

% % 2026年PHENET边界坐标
xmin = 673840; % 左边界
ymin = 5339320; % 下边界
xmax = 673960; % 右边界
ymax = 5339480; % 上边界
outfolder = '.\2_result\phenet_2026\phenet_2026-04-22\';
if ~exist(outfolder, 'dir'); mkdir(outfolder); end

% % % 2021年T147边界坐标
% xmin = 696860; % 左边界
% ymin = 5367500; % 下边界
% xmax = 697160; % 右边界
% ymax = 5367920; % 上边界
% outfolder = '.\2_result\T147\T147_20210730\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end

% % 2022年Grafenfeld边界坐标
% xmin = 697380; % 左边界
% ymin = 5367220; % 下边界
% xmax = 697800; % 右边界
% ymax = 5367680; % 上边界
% outfolder = '.\2_result\Grafenfeld2022\Grafenfeld_20220630\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end

% 
% % 2023年D13边界坐标
% xmin = 700420; % 左边界
% ymin = 5364080; % 下边界
% xmax = 700620; % 右边界
% ymax = 5364240; % 上边界
% outfolder = '.\2_result\2023_D13\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end

% 2023年U3_4边界坐标
% xmin = 673448.480000; % 左边界
% ymin = 5339926.230000; % 下边界
% xmax = 673624.510000; % 右边界
% ymax = 5340101.660000; % 上边界
% outfolder = '.\2_result\2023_U3_4\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end


% % 2023年U3_4边界坐标
% xmin = 673440; % 左边界
% ymin = 5339900; % 下边界
% xmax = 673640; % 右边界
% ymax = 5340120; % 上边界
% outfolder = '.\2_result\2023_U3_4\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end

% % 定义裁切的边界坐标 R014
% xmin = 673800; % 左边界
% ymin = 5338750; % 下边界
% xmax = 673980; % 右边界
% ymax = 5338970; % 上边界
% outfolder = '.\2_result\2024_Roggenstein\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end



% 定义裁切的边界坐标 Gra
% xmin = 697540; % 左边界
% ymin = 5367340; % 下边界
% xmax = 697780; % 右边界
% ymax = 5367540; % 上边界
% outfolder = '.\2_result\2024test\';
% if ~exist(outfolder, 'dir'); mkdir(outfolder); end

%% 

% folder = 'D:\N_mapping_2021_2022\satillite2021-2022\database\S2B_MSIL2A_20220615T101559_N0400_R065_T32UPU_20220615T132635.SAFE\';
folder = 'D:\OneDrive - TUM\TUM_PA_group\N_monitoring\DATAPROCESSING\氮估算代码\2_result\phenet_2026\phenet_2026-04-22\S2B_MSIL2A_20260422T101019_N0512_R022_T32UPU_20260422T140454.SAFE\';

%%%%%%%%%%%%%%%%%%%%%%%%%处理 10 米分辨率的波段%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
band_names = {'B02', 'B03', 'B04', 'B08'};
for bandi=1:length(band_names)
    % 定义输入文件和输出文件路径
    files = dir([folder, '**\R10m\*', band_names{bandi}, '_10m.jp2']);
    input_file = [files(1).folder, '\', files(1).name];
    output_file = [outfolder, files(1).name(1:end-3), 'tif'];

    % 定义EPSG代码，确保使用正确的坐标参考系统
    epsgCode = 32632; % 示例EPSG代码 (UTM zone 32N)
    
    % 构建GDAL裁切命令，确保包括EPSG代码
    gdalCommand = sprintf('gdal_translate -projwin %f %f %f %f -a_srs EPSG:%d "%s" "%s"', ...
        xmin, ymax, xmax, ymin, epsgCode, input_file, output_file);

    [status, cmdout] = system(gdalCommand);
    if status ~= 0
        error('GDAL command failed: %s', cmdout);
    else
        disp('GDAL translate successful.');
    end

end

%%

%%%%%%%%%%%%%%%%%%%%%%%%%%%处理 20 米分辨率的波段%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
band_names = {'B05', 'B06', 'B07', 'B8A', 'B11', 'B12'};
for bandi=1:length(band_names)
    % 定义输入文件和输出文件路径
    files = dir([folder, '**\R20m\*', band_names{bandi}, '_20m.jp2']);
    input_file = [files(1).folder, '\', files(1).name];
    output_file = [outfolder, files(1).name(1:end-3), 'tif'];

    % 定义EPSG代码，确保使用正确的坐标参考系统
    epsgCode = 32632; % 示例EPSG代码 (UTM zone 32N)
    targetResolution = 10;

    % 构建GDAL裁切命令，确保包括EPSG代码
    gdalCommand = sprintf('gdal_translate -projwin %f %f %f %f -tr %d %d -r near -a_srs EPSG:%d "%s" "%s"', ...
                      xmin, ymax, xmax, ymin, targetResolution, targetResolution, epsgCode, input_file, output_file);

    [status, cmdout] = system(gdalCommand);
    if status ~= 0
        error('GDAL command failed: %s', cmdout);
    else
        disp('GDAL translate successful.');
    end

end




