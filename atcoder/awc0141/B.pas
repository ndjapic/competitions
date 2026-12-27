program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, i, j, k: int32;
	s: array [1 .. NN] of int32;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	result := comparevalue(s[r], s[l]);
	if result = 0 then
		result := comparevalue(l, r);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, k);

	p := tlist<int32>.create;
	for i := 1 to n do begin
		read(s[i]);
		j := p.add(i);
		p.exchange(j, random(j+1));
	end;
	readln;

	p.sort(tcomparer<int32>.construct(cmp));
	writeln(p[k-1]);
	p.free;
end.
