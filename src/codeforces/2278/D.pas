program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
uses
	generics.collections, generics.defaults, math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, j, ai: int32;
	d, co, op, mnco, mnop: int64;
	a: tlist<int32>;
	s: array [0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	a := tlist<int32>.create;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		a.clear;
		for i := 0 to n-1 do begin
			read(ai);
			a.add(ai);
		end;
		readln;
		a.sort;

		s[0] := 0;
		for i := 0 to n-1 do s[i+1] := s[i] + a[i];

		mnco := high(int64);
		mnop := high(int64);
		for i := 0 to n-1 do begin
			co := 0;
			op := 0;

			for j := i+1 to n-1 do begin
				d := a[j] - a[j-1];
				inc(co, d * j);
				inc(op, d);
			end;

			for j := 0 to i-1 do begin
				d := a[j+1] - a[j];
				inc(co, d * (n-1-j));
				inc(op, d);
			end;

			mnco := min(mnco, co);
			mnop := min(mnco, op);
		end;

		writeln(mnco, ' ', mnop);

	end;
	a.free;
end.
