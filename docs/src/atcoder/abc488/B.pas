program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	s: string;
	ch: char;
	seen: array ['a' .. 'z'] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);

	for ch := 'a' to 'z' do seen[ch] := false;

	for ch in s do
		if not seen[ch] then begin
			write(ch);
			seen[ch] := true;
		end;
	writeln;
end.
