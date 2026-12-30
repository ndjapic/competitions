program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	i: int32;
	ch: char;
	s: array [1 .. 3] of string;
	t: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	for i := 1 to 3 do readln(s[i]);
	readln(t);

	for ch in t do begin
		i := ord(ch) - ord('0');
		write(s[i]);
	end;
	writeln;
end.
