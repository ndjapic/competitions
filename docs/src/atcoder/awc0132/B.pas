program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort #bisect
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	n, i: int32;
	ans: int64;
	s, c: array [1 .. NN] of int32;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	result := comparevalue(s[l], s[r]);
end;

function bisectr(x: int32): int32;
var
	l, r, m: int32;
begin
	l := -1;
	r := n;
	while r-l > 1 do begin
		m := (r+l) div 2;
		if s[p[m]] < x then // s[p[l]] < x <= s[p[r]]
			l := m
		else
			r := m;
	end;
	result := r;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n);

	p := tlist<int32>.create;
	for i := 1 to n do begin
		readln(s[i], c[i]);
		p.add(i);
		p.exchange(i-1, random(i));
	end;
	p.sort(tcomparer<int32>.construct(cmp));

	ans := 0;
	for i in p do
		if c[i] > s[i] then
			inc(ans, bisectr(c[i]) - bisectr(s[i]) - 1);

	writeln(ans);
	p.free;
end.
