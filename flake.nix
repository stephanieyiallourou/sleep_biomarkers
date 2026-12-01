{
  description = "Reproducible environment for the sleep biomarker analysis";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
    in
    {
      devShells = nixpkgs.lib.genAttrs systems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          rPackages = with pkgs.rPackages; [
            targets
            visNetwork
            crew
            tarchetypes
            quarto
            knitr
            base64enc
            jsonlite
            cowplot
            qs2
            dotenv
            ggnewscale
            car
            readr
            tidyverse
            rms
            readxl
            haven
            data_table
            ggplot2
            ggpubr
            visreg
            dplyr
            emmeans
            marginaleffects
            r2symbols
            broom
            stringr
            mgcv
            sjPlot
            sandwich
            lmtest
            parallelly
            languageserver
          ];
        in
        {
          default = pkgs.mkShell {
            env.R_LIBS_USER = "./.Rlib";
            packages = [
              pkgs.R
              pkgs.quarto
              pkgs.radian
              pkgs.air-formatter
            ] ++ rPackages;
          };
        });
    };
}
