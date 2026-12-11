program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 100 * 1000;
var
	n, i, j, k: int32;
	f: array [1 .. NN] of int32;
	c: array [1 .. NN] of int8;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	result := comparevalue(f[l], f[r]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	for i := 1 to n do c[i] := 0;

	p := tlist<int32>.create;
	for j := 1 to 3*n do begin
		read(i);
		inc(c[i]);

		if c[i] = 2 then begin
			f[i] := j;
			k := p.add(i);
			p.exchange(k, random(k+1));
		end;
	end;
	readln;
	p.sort(tcomparer<int32>.construct(cmp));

	for k := 0 to n-2 do write(p[k], ' ');
	writeln(p[n-1]);

	p.free;
end.
