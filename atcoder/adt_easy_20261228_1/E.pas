program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, x, d, ans: int32;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	n := length(s);
	ans := n;
	x := ord('0');

	for i := n downto 1 do begin
		d := ord(s[i]) - x;
		if d < 0 then inc(d, 10);
		inc(ans, d);
		x := ord(s[i]);
	end;

	writeln(ans);
end.
