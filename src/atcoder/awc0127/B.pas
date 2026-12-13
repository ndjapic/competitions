program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 1000 * 1000;
var
	n, i, q, k, ans: int32;
	c: char;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);
	readln(s);

	ans := 0;
	for i := 2 to n do
		if s[i-1] = s[i] then inc(ans);

	for k := 1 to q do begin
		readln(i, c, c);

		if (i > 1) and (s[i-1] = s[i]) then dec(ans);
		if (i < n) and (s[i] = s[i+1]) then dec(ans);

		s[i] := c;

		if (i > 1) and (s[i-1] = s[i]) then inc(ans);
		if (i < n) and (s[i] = s[i+1]) then inc(ans);

		writeln(ans);
	end;
end.
