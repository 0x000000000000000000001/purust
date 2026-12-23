{ pkgs, inputs }:
let
  manifest = builtins.fromJSON (builtins.readFile ../package.json);
  source = pkgs.lib.fileset.toSource {
    root = ../.;
    fileset = pkgs.lib.fileset.unions [
      ../src
      ../runtime
      ../tools/embed-native-runtime.mjs
      ../bin/purust
      ../docs
      ../package.json
      ../spago.yaml
      ../spago.lock
      ../LICENSE
      ../README.md
      ../CHANGELOG.md
      ../CODE_OF_CONDUCT.md
      ../CONTRIBUTING.md
      ../NOTICE
      ../SECURITY.md
      ../THIRD_PARTY_NOTICES.md
    ];
  };
in
pkgs.mkSpagoDerivation {
  pname = "purust";
  version = manifest.version;
  src = source;
  spagoYaml = ../spago.yaml;
  spagoLock = ../spago.lock;

  preBuild = ''
    substituteInPlace spago.yaml spago.lock \
      --replace-fail '../../purescript-backend-optimizer-purust' '${inputs.pbo}' \
      --replace-fail '../../mu-purust' '${inputs.mu}' \
      --replace-fail '../../purwgsl/kernel' '${inputs.purwgsl}/kernel' \
      --replace-fail '../purust-st' '${inputs.purust-st}' \
      --replace-fail '../purust-unsafe-coerce' '${inputs.purust-unsafe-coerce}' \
      --replace-fail '../purust-assert' '${inputs.purust-assert}'
  '';

  # Building the JavaScript compiler host only needs stock prebuilt purs 0.15.16
  # and spago 1.0.3 (no GHC build, no purs-tast fork).
  nativeBuildInputs = [
    pkgs.purs-bin.purs-0_15_16
    pkgs.spago-bin.spago-1_0_3
    pkgs.nodejs_24
    pkgs.esbuild
    pkgs.makeWrapper
  ];

  buildPhase = ''
    node tools/embed-native-runtime.mjs
    spago build --offline
    spago bundle --module Main --platform node --outfile bin/purust.js --bundle-type app --minify --offline
  '';

  installPhase = ''
    export destination=$out/libexec/purust
    mkdir -p "$destination" "$out/bin"
    node --input-type=module <<'JS'
    import { cpSync, mkdirSync, readFileSync } from 'node:fs';
    import { dirname, join } from 'node:path';
    const manifest = JSON.parse(readFileSync('package.json', 'utf8'));
    for (const rel of [...manifest.files, 'package.json']) {
      const target = join(process.env.destination, rel);
      mkdirSync(dirname(target), { recursive: true });
      cpSync(rel, target, { recursive: true });
    }
    JS
    makeWrapper ${pkgs.nodejs-slim_24}/bin/node "$out/bin/purust" \
      --add-flags "--expose-gc --stack-size=65536 --max-old-space-size=16384" \
      --add-flags "$destination/bin/purust.js"
  '';

  meta = {
    description = "Autonomous PureScript-to-Rust compiler";
    homepage = "https://github.com/0x000000000000000000001/purust";
    license = pkgs.lib.licenses.mit;
    mainProgram = "purust";
  };
}
