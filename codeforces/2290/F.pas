program _F;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i: int32;
	s: int64;
	b, p, q: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		s := 0;
		for i := 1 to n do begin
			read(b[i]);
			inc(s, b[i]);
		end;
		readln;

		for x := 1 to n do begin
			i := n;
			while b[x] <> 0 do ...
		end;

		if s <> 0 then
			writeln(-1)
		else begin
			for i := 1 to n-1 do write(p[i], ' ');
			writeln(p[n]);
		end;

	end;
end.
