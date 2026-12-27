program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, k, x: int32;
	a: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	a := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, k);

		a.clear;
		for i := 0 to n-1 do begin
			read(x);
			a.add(x);
			a.exchange(i, random(i+1));
		end;
		readln;
		a.sort;

		if (k = n) or (a[n-k-1] < a[n-1]) then begin
			writeln('YES');
			for i := n-k to n-1 do write(a[i], ' ');
			for i := n-k-1 downto 0 do write(a[i], ' ');
			writeln;
		end else
			writeln('NO');

	end;
	a.free;
end.
