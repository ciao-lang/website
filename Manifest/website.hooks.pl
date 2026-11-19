:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title, "Bundle Hooks for Ciao website").

% ---------------------------------------------------------------------------

% foreign_dep(node) {
%     cmd(node).
%     comment("Node (http://nodejs.org)").
% }.
% foreign_dep(npm_packages) {
%     build_system(npm).
%     % Some web fonts
%     package('source-sans-pro'). % https://github.com/adobe-fonts/source-sans-pro
%     package('source-code-pro'). % https://github.com/adobe-fonts/source-code-pro
% }.

% ---------------------------------------------------------------------------

:- use_module(ciaobld(lpdoc_aux), [invoke_lpdoc/1]).
:- use_module(ciaobld(config_common), [site_root_dir/1]).
:- use_module(library(system), [working_directory/2]).
:- use_module(library(system_extra), [mkpath/1]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(site_aux)).

% (hook)
custom_run(dist, []) :- !,
    site_build.

site_build :-
    gen_static_html,
    site_link_npm_node_modules,
    site_link_builddoc.

sitedef := ~bundle_path(website, 'src/SITE.pl').

% Prepare static HTML (with LPdoc)
gen_static_html :-
    Settings = ~sitedef,
    Dist = ~site_root_dir,
    mkpath(Dist),
    working_directory(Old, Dist),
    OutDirOpt = ~atom_concat('--output_dir=', Dist),
    % Regenerate from scratch.  --clean removes only the files at the top
    % of the site root that match LPdoc's output names; the manuals stay
    % (they are in build/doc, linked from the site root's ciao/build/doc)
    invoke_lpdoc([OutDirOpt, '--clean', Settings]), % temporary?
    invoke_lpdoc([OutDirOpt, '-t', 'html', Settings]),
    working_directory(_, Old).

% ---------------------------------------------------------------------------

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(builder_aux), [generate_config_auto/3]).

% (hook)
prepare_build_bin :-
    ConfigFile = ~bundle_path(website, 'src/website_config_auto.pl'),
    % HasBundles = [
    %     ciaoviz % (for catalog_ui)
    % ],
    HasBundles = [],
    generate_config_auto(ConfigFile, website, HasBundles).
