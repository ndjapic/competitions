program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, i, t, ans: int32;
	s, e: array [1 .. NN] of int32;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	result := comparevalue(s[l], s[r]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, t);

	p := tlist<int32>.create;
	for i := 1 to n do begin
		readln(s[i], e[i]);
		p.add(i);
		p.exchange(i-1, random(i));
	end;
	p.sort(tcomparer<int32>.construct(cmp));

	ans := max(s[p[0]], t - e[p[n-1]]);
	for i := 1 to n-1 do
		ans := max(ans, s[p[i]] - e[p[i-1]]);

	p.free;
	writeln(ans);
end.
