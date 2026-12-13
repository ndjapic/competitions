program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort #graph #dag
uses
	generics.collections,
	generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, m, i, k, u, v: int32;
	d: real;
	h: array [1 .. NN] of int32;
	w: array [1 .. NN] of real;
	nei: array [1 .. NN] of tlist<int32>;
	dam: array [1 .. NN] of boolean;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function compareh(constref l, r: int32): int32;
begin
	result := comparevalue(h[r], h[l]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, k);

	for v := 1 to n do read(h[v]); readln;

	p := tlist<int32>.create;
	for v := 1 to n do begin
		read(w[v]);
		p.add(v);
		nei[v] := tlist<int32>.create;
		dam[v] := false;
	end;
	readln;

	for i := 1 to m do begin
		readln(u, v);
		if h[u] > h[v] then
			nei[u].add(v)
		else if h[v] > h[u] then
			nei[v].add(u);
	end;

	for i := 1 to k do begin
		read(v);
		dam[v] := true;
	end;
	if k > 0 then readln;

	p.sort(tcomparer<int32>.construct(compareh));

	for i := 0 to n-1 do begin
		u := p[i];
		if not dam[u] and (nei[u].count > 0) then begin
			d := w[u] / nei[u].count;
			for v in nei[u] do w[v] := w[v] + d;
			w[u] := 0;
		end;
	end;

	for v := 1 to n do begin
		write(w[v]:0:6);
		if v < n then write(' ');
		nei[v].free;
	end;
	writeln;
	p.free;
end.
