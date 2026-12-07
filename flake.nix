{
  description = "Reproducible environment for the sleep biomarker analysis";

  inputs.workbench.url = "git+ssh://git@git.bepis.lol:12595/beau/r-workbench.git";

  outputs =
    { workbench, ... }:
    workbench.lib.mkProject {
      src = ./.;
      # R packages beyond the workbench base set.
      rPackages = p: [
        p.base64enc
        p.cowplot
        p.ggnewscale
        p.lmtest
        p.marginaleffects
        p.parallelly
        p.rms
        p.sandwich
        p.visNetwork
      ];
    };
}
