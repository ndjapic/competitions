program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	n, k, l, r, d: int32;
	h: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	l := 1;
	d := 1;
	for r := 1 to n do begin
		readln(h[r]);
		if h[r] = h[l] then
			d := max(d, r-l+1)
		else
			l := r;
	end;

	if d >= k then
		writeln('Yes')
	else
		writeln('No');
end.
