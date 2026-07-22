{
  description = "Developmental environment for Nature Methods paper - lasertrapr";
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system: let
      #nixpkgs
      pkgs = nixpkgs.legacyPackages.${system};

    tex = (pkgs.texlive.combine {
      inherit (pkgs.texlive) scheme-full;
      });

lasertrapr = pkgs.rPackages.buildRPackage {
        name = "lasertrapr";
        src = pkgs.fetchFromGitHub{
          owner = "brentscott93";
          repo = "lasertrapr";
          rev = "f70a4629fcb6ae14e1166a4c8cd785a12020b0c4";
          sha256 = "0y7n0kyvd5vvxmfhv95y0d2gzf6wyr778qr254xxi4wrq5vly351";
};
propagatedBuildInputs = with pkgs.rPackages; [
    config
    golem
    processx
    shiny
    DT
    htmltools
    shinydashboard
    shinyWidgets
    dygraphs 
    RcppRoll
    shinyjs
    pracma
    fresh
    changepoint
    gridExtra
    shinycssloaders
    hexbin
    depmixS4
    RColorBrewer
    rmarkdown
    data_table
    cowplot
    broom
    drc
    truncdist
    colourpicker
    minpack_lm
    purrr
    ggplot2
    dplyr
    stringr
    shinyFiles
    flexdashboard
    ggtext
    ];
    };

    in {
      devShells.default = pkgs.mkShell {
        nativeBuildInputs = [ pkgs.bashInteractive ];
        buildInputs = with pkgs; [ R
                                   tex
                                   lasertrapr  
                                   ghostscript
                                   rPackages.ggplot2
                                   rPackages.scales
                                   rPackages.purrr
                                   rPackages.readr
                                   rPackages.tidyr
                                   rPackages.dplyr
                                   rPackages.ggtext
                                   rPackages.here
                                   rPackages.readxl
                                   rPackages.data_table
                                   rPackages.cowplot
                                   rPackages.magick
                                   rPackages.rsvg
                                   rPackages.pdftools
                                   rPackages.RcppRoll
                                   rPackages.depmixS4
                                   rPackages.changepoint];
      };
    });
}
