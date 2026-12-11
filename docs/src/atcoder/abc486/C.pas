program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, k, ans: int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);
	readln(s);

	ans := 0;

	for i := 1 to k do
		if s[i] = 'o' then inc(ans);

	for i := k+1 to n do
		if (s[i-k] = '.') and (s[i] = 'o') then inc(ans);

	writeln(ans);
end.
