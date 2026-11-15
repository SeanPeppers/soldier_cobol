{ pkgs ? import <nixpkgs> { } }:
pkgs.mkShell { packages = [ pkgs.gnucobol.bin pkgs.gnumake ]; }
