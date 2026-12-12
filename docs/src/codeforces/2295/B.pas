program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, j, x: int32;
	ans: int64;
	a: array [1 .. NN] of int32;
	p: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	Result := CompareValue(a[r], a[l]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	p := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		p.clear;
		for i := 1 to n do begin
			read(a[i]);
			p.add(i);
			p.exchange(i-1, random(i));
		end;
		readln;
		p.sort(TComparer<int32>.Construct(cmp));

		ans := 0;
		i := 1;
		for j in p do begin
			inc(ans, abs(i-j));
			i := j;
		end;

		writeln(ans);

	end;
	p.free;
end.
