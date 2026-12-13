program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 500 * 1000;
var
	n, i, c1, ans: int32;
	s: string;
	c: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	c[0] := 0;
	for i := 1 to n do begin
		c[i] := c[i-1];
		if s[i] = '1' then inc(c[i]);
	end;

	ans := n;
	c1 := c[n];
	for i := c1 to n do
		ans := min(ans, c[i-c1] + c1 - c[i]);

	writeln(ans);
end.
