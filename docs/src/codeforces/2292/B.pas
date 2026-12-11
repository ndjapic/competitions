program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	notc, tci, n, k, i, x: int32;
	p, s, ans: int64;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	a := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k, p);

		a.clear;
		for i := 1 to n do begin
			read(x);
			a.add(x);
			a.exchange(i-1, random(i));
		end;
		readln;
		a.sort;

		ans := 0;
		s := 0;
		for i := 0 to n-1 do begin
			inc(s, a[i]);
			if (i+1) mod k = 0 then begin
				inc(ans, max(s, p));
				s := 0;
			end;
		end;

		writeln(ans + s);

	end;
	a.free;
end.
