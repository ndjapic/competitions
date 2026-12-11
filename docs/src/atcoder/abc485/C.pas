program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 300 * 1000;
var
	n, i: int32;
	c, l, r: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for i := 1 to n do read(c[i]); readln;

	l[1] := n;
	r[n] := n;

	for i := 2 to n do
		if c[i-1] = c[i] then
			l[i] := l[i-1] + 1
		else
			l[i] := 1;

	for i := n-1 downto 1 do
		if c[i+1] = c[i] then
			r[i] := r[i+1] + 1
		else
			r[i] := 1;

	for i := 1 to n do begin
		write(min(l[i], r[i]));
		if i < n then write(' ');
	end;
	writeln;
end.
