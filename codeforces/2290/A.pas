program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, generics.defaults;
const
	N = 3;
var
	notc, tci, i, x: int32;
	a: tlist<int8>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;
	a := tlist<int8>.create;

	readln(notc);
	for tci := 1 to notc do begin

		a.clear;
		for i := 1 to N do begin
			read(x);
			a.add(x);
			a.exchange(i-1, random(i));
		end;
		readln;
		a.sort;

		if (a[2] - a[1] = 1) and (a[1] - a[0] = 1) then
			writeln('YES')
		else
			writeln('NO');

	end;
	a.free;
end.
