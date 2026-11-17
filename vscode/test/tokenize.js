// Tokenize with VS Code's own vscode-textmate + onig.wasm (nothing installed).
// Run with VS Code's executable as Node: ELECTRON_RUN_AS_NODE=1 VSCODE_EXECUTABLE tokenize.js GRAMMAR (dump FILE | check CASES.json | scan FILES...)
const fs = require('fs');
// Electron sets process.resourcesPath also under ELECTRON_RUN_AS_NODE
if (!process.resourcesPath) {
	console.error("run with VS Code's executable as Node: ELECTRON_RUN_AS_NODE=1 VSCODE_EXECUTABLE tokenize.js ...");
	process.exit(2);
}
const APP = process.resourcesPath + '/app';
const tm = require(APP + '/node_modules.asar/vscode-textmate');
const onig = require(APP + '/node_modules.asar/vscode-oniguruma');

async function grammar(path) {
	await onig.loadWASM(fs.readFileSync(APP + '/node_modules.asar.unpacked/vscode-oniguruma/release/onig.wasm').buffer);
	const reg = new tm.Registry({
		onigLib: Promise.resolve({ createOnigScanner: p => new onig.OnigScanner(p), createOnigString: s => new onig.OnigString(s) }),
		// The main grammar from the command line; grammars it includes (source.ngs.builtins) by scopeName, as listed in package.json
		loadGrammar: async scope => {
			let p = path;
			if (scope !== 'source.ngs') {
				const ext = require('path').resolve(path, '../..');
				const g = JSON.parse(fs.readFileSync(ext + '/package.json', 'utf8')).contributes.grammars.find(g => g.scopeName === scope);
				if (!g) throw new Error(`grammar ${scope} is not listed in ${ext}/package.json`);
				p = ext + '/' + g.path;
			}
			return tm.parseRawGrammar(fs.readFileSync(p, 'utf8'), p);
		},
	});
	return reg.loadGrammar('source.ngs');
}

function tokens(g, text) {
	let st = tm.INITIAL;
	const out = [];
	text.split('\n').forEach((line, ln) => {
		const r = g.tokenizeLine(line, st);
		for (const t of r.tokens) out.push({ ln, text: line.slice(t.startIndex, t.endIndex), scopes: t.scopes.slice(1) });
		st = r.ruleStack;
	});
	return out;
}

(async () => {
	const [, , gpath, mode, arg] = process.argv;
	if (!['dump', 'check', 'scan'].includes(mode) || !arg) {
		console.error('usage: tokenize.js GRAMMAR (dump FILE | check CASES.json | scan FILES...)');
		process.exit(2);
	}
	const g = await grammar(gpath);
	if (mode === 'scan') {
		// Signs of a runaway region: open regions at EOF, a regexp spanning lines; plus top-level command lines for review
		for (const f of process.argv.slice(4)) {
			let st = tm.INITIAL;
			const lines = fs.readFileSync(f, 'utf8').split('\n');
			lines.forEach((line, ln) => {
				const r = g.tokenizeLine(line, st);
				const ts = r.tokens;
				if (ts.length && ts[0].scopes.includes('string.regexp.ngs') && ln) console.log(`${f}:${ln + 1}: REGEXP-CONT ${line.trim().slice(0, 80)}`);
				if (ts.some(t => t.scopes.includes('meta.command.top-level.ngs')) && !(st.depth > 1)) console.log(`${f}:${ln + 1}: TOPCMD ${line.trim().slice(0, 80)}`);
				st = r.ruleStack;
			});
			if (st.depth > 1) console.log(`${f}: OPEN-AT-EOF depth ${st.depth}`);
		}
		return;
	}
	if (mode === 'dump') {
		for (const t of tokens(g, fs.readFileSync(arg, 'utf8'))) console.log(`${t.ln + 1}\t${JSON.stringify(t.text)}\t${t.scopes.join(' ')}`);
		return;
	}
	// check: [{src, expect: [[text, scope], ...]}]; "scope" = a scope of the token starts with it, "!scope" = none does
	let fail = 0;
	for (const c of JSON.parse(fs.readFileSync(arg, 'utf8'))) {
		const ts = tokens(g, c.src);
		for (const [text, scope] of c.expect) {
			const t = ts.find(t => t.text.trim() === text);
			const ok = t && (scope.startsWith('!') ? !t.scopes.some(s => s.startsWith(scope.slice(1))) : t.scopes.some(s => s.startsWith(scope)));
			if (!ok) { fail++; console.log(`FAIL ${JSON.stringify(c.src)}: ${JSON.stringify(text)} expected ${scope}, got ${t ? t.scopes.join(' ') : 'no such token'}`); }
		}
	}
	console.log(fail ? `${fail} failed` : 'all passed');
	process.exitCode = fail ? 1 : 0;
})();
