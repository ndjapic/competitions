program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	N = 5;
var
	i, j, c, ans: int32;
	s: array [1 .. N] of string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	ans := 5;

	for i := 1 to N do begin
		readln(s[i]);
		c := 0;
		for j := 1 to N do
			if s[i][j] = '.' then inc(c);
		ans := min(ans, c);
	end;

	for j := 1 to N do begin
		c := 0;
		for i := 1 to N do
			if s[i][j] = '.' then inc(c);
		ans := min(ans, c);
	end;

	c := 0;
	for i := 1 to N do
		if s[i][i] = '.' then inc(c);
	ans := min(ans, c);

	c := 0;
	for i := 1 to N do
		if s[i][6-i] = '.' then inc(c);
	ans := min(ans, c);

	writeln(ans);
end.
