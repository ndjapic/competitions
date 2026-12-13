program _A2;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
var
	notc, tci, n, i, ai, x, y: int32;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	a := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		a.clear;
		for i := 0 to n-1 do begin
			read(ai);
			a.add(ai);
			a.exchange(i, random(i+1));
		end;
		readln;
		a.sort;

		x := 0;
		y := 0;
		for i := n-1 downto 0 do
			if x < y then
				inc(x, 1 shl a[i])
			else
				inc(y, 1 shl a[i]);

		writeln(int64(x) * y);

	end;
	a.free;
end.
